
!                    *********************
                     SUBROUTINE PROPA_F
!                    *********************
!
     & ( FNEW, CF, NDIRE , NPOIN2, NF, DT)
!
!***********************************************************************
! TOMAWAC   V6P1                                   23/06/2011
!***********************************************************************
!
!brief   COMPUTES THE PROAGATION IN SPECTRAL SPACE ()
!
!note
!
!reference
!
!+
!
!
!history  A BREUGEM (IMDC)
!+        07/05/2020
!+        V8P1
!+   Calcul
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| FNEW              |<--| DIRECTIONAL SPECTRUM
!| NF             |-->| NUMBER OF FREQUENCIES
!| NDIRE          |-->| NUMBER OF DIRECTIONS
!| NPOIN2         |-->| NUMBER OF POINTS IN 2D MESH


!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL, ONLY : P_DMAX
      USE DECLARATIONS_TOMAWAC, ONLY : F1, ADV_SCH_F, RAISF,
     & UPDATE_CHAR, DEUPI

!      USE INTERFACE_TOMAWAC, EX_PROPA_SPEC => PROPA_SPEC
      IMPLICIT NONE
!
!.....VARIABLES IN ARGUMENT
!     """"""""""""""""""""
      INTEGER, INTENT(IN)            :: NF, NDIRE, NPOIN2
      DOUBLE PRECISION, INTENT(IN)   :: CF(NPOIN2,NDIRE,NF)
      DOUBLE PRECISION, INTENT(INOUT)   :: FNEW(NPOIN2,NDIRE,NF)

      DOUBLE PRECISION, INTENT(IN)   :: DT
!
!.....LOCAL VARIABLES
!     """""""""""""""""

      DOUBLE PRECISION :: C_MIN, C_PLUS, FPLUS, FMIN, DF1,DF2
      DOUBLE PRECISION :: FU,FD,FC,DTMP
      INTEGER :: IMIN1, IPLUS1, IU,IC,ID
      INTEGER :: IP, ITHETA, I_ITER, IFF, IERR
      DOUBLE PRECISION ::  DF, TMP,FFU,FFC,FFD,
     &   COEFMIN1,COEFPLUS1, COEFU,COEFD, COEFC

      DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:), SAVE :: DT_TMP,
     &      DF_ALL, F_ALL, COEF_ALL
      INTEGER, ALLOCATABLE, DIMENSION(:), SAVE :: N_ITER, IFF_ALL
      DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:,:,:), SAVE :: FOLD
      LOGICAL, SAVE :: DEJA  = .FALSE.
      INTEGER, SAVE :: N_ITERMAX
      DOUBLE PRECISION :: N_ITERMEAN

      !NO REFRACTION
      IF (ADV_SCH_F.EQ.0) THEN
           RETURN
      ENDIF

      IF (.NOT.DEJA) THEN
         DEJA = .TRUE.
         ALLOCATE (FOLD(NPOIN2,NDIRE,NF),STAT=IERR)
         CALL CHECK_ALLOCATE(IERR,'PROPA_SPEC:FOLD')
         ALLOCATE (DT_TMP(NPOIN2),STAT=IERR)
         CALL CHECK_ALLOCATE(IERR,'PROPA_SPEC:DT_TMP')
         ALLOCATE (N_ITER(NPOIN2),STAT=IERR)
         CALL CHECK_ALLOCATE(IERR,'PROPA_SPEC:N_ITER')
         ALLOCATE (DF_ALL(NF),STAT=IERR)
         CALL CHECK_ALLOCATE(IERR,'PROPA_SPEC:DF_ALL')
         DO IFF = 1,NF
            !note bin width (central scheme is half the width of the bins to the side)
            DF_ALL(IFF) = 2.0D0/(RAISF**(IFF+1)-RAISF**(IFF-1))/F1
         ENDDO
         !lookup tables instead of using cque
         ALLOCATE (F_ALL(-1:NF+2),STAT=IERR)
         CALL CHECK_ALLOCATE(IERR,'PROPA_SPEC:F_ALL')
         ALLOCATE (COEF_ALL(-1:NF+2),STAT=IERR)
         CALL CHECK_ALLOCATE(IERR,'PROPA_SPEC:COEF_ALL')
         ALLOCATE (IFF_ALL(-1:NF+2),STAT=IERR)
         CALL CHECK_ALLOCATE(IERR,'PROPA_SPEC:COEF_ALL')
         DO IFF=-1,NF+2
             CALL CQUEUE(IFF,IFF_ALL(IFF),COEF_ALL(IFF))
             F_ALL(IFF) = F1*RAISF**(IFF)
         ENDDO


      ENDIF


!     DETERMINE MAXIMUM TIME STEP FOR PROPAGATION OF F (ONLY NEED IF HYDRODYNAMICS IS UPDATED
      IF(UPDATE_CHAR) THEN
          DT_TMP = 0.0D0
          DO IP=1,NPOIN2
            DO ITHETA = 1,NDIRE
               TMP = MAXVAL(ABS(CF(IP,ITHETA,:)*DF_ALL))
               DT_TMP(IP) = MAX(DT_TMP(IP),TMP)
            ENDDO
          ENDDO
          N_ITER = MAX(CEILING(DT_TMP*DT),1)
          N_ITERMAX = MAXVAL(N_ITER)
          DT_TMP = DT/(DBLE(N_ITER))
          N_ITERMEAN = DBLE(SUM(N_ITER))/DBLE(SIZE(N_ITER))
          WRITE(LU,*) 'SUBITERATIONS FOR F ',N_ITERMEAN,N_ITERMAX
      ENDIF

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
      DO I_ITER = 1,N_ITERMAX
        !update old variable
        DO IFF = 1,NF
          DO ITHETA=1,NDIRE
            DO IP=1,NPOIN2
             FOLD(IP,ITHETA,IFF) = FNEW(IP,ITHETA,IFF)
            ENDDO
          ENDDO
        ENDDO
        SELECT CASE (ADV_SCH_F)
         CASE (0)
         ! NO REFRACTION
         CASE (1)
         ! UPWIND SCHEME
           DO IFF =1,NF
             !note bin width (central scheme is half the width of the bins to the side)
             DF = 0.5D0*(F_ALL(IFF+1)-F_ALL(IFF-1))
             !FOR EXTRAPOLATION AT THE BOUNDARIES
             IMIN1     = IFF_ALL(IFF-1)
             COEFMIN1  = COEF_ALL(IFF-1)
             IPLUS1    = IFF_ALL(IFF+1)
             COEFPLUS1 = COEF_ALL(IFF+1)
             DO ITHETA=1,NDIRE
               DO IP=1,NPOIN2
                  IF (I_ITER.LE.N_ITER(IP)) THEN
                    DTMP = DT_TMP(IP)/DF
                    C_MIN  = 0.5*(CF(IP,ITHETA,IMIN1) +
     &                            CF(IP,ITHETA,IFF))
                    C_PLUS = 0.5*(CF(IP,ITHETA,IPLUS1) +
     &                            CF(IP,ITHETA,IFF))
                     !FLUXES
                    FPLUS = FOLD(IP,ITHETA,IPLUS1)*MIN(C_PLUS,0.0D0)
     &                           * COEFPLUS1 +
     &                      FOLD(IP,ITHETA,IFF)  *MAX(C_PLUS,0.0D0)
                    FMIN  = FOLD(IP,ITHETA,IFF)  *MIN(C_MIN ,0.0D0) +
     &                      FOLD(IP,ITHETA,IMIN1)*MAX(C_MIN ,0.0D0)
     &                           * COEFMIN1
                     !UPDATE
                    FNEW(IP,ITHETA,IFF) = FOLD(IP,ITHETA,IFF) +
     &                  DTMP*(FMIN - FPLUS)
                  ENDIF
               ENDDO !ip
             ENDDO !itheta
           ENDDO !iff
         CASE (2)
         ! UNO SCHEME
           DO IFF =1,NF
             DF = 0.5D0*(F_ALL(IFF+1)-F_ALL(IFF-1))
             !FOR EXTRAPOLATION AT THE BOUNDARIES
             IMIN1     = IFF_ALL(IFF-1)
             COEFMIN1  = COEF_ALL(IFF-1)
             IPLUS1    = IFF_ALL(IFF+1)
             COEFPLUS1 = COEF_ALL(IFF+1)
             DO ITHETA=1,NDIRE
                DO IP=1,NPOIN2
                   IF (I_ITER.LE.N_ITER(IP)) THEN
                    DTMP = DT_TMP(IP)/DF
                    C_MIN  = 0.5*(CF(IP,ITHETA,IMIN1) +
     &                            CF(IP,ITHETA,IFF))
                    C_PLUS = 0.5*(CF(IP,ITHETA,IPLUS1) +
     &                            CF(IP,ITHETA,IFF))

                    !UPSTREAM AND DOWNSTREAM POINTS MIN FLUX
                    !to check
                    IF (C_MIN.GT.0.0) THEN
                      IU = IFF_ALL(IFF-2)
                      IC = IFF_ALL(IFF-1)
                      ID = IFF_ALL(IFF)
                      COEFU = COEF_ALL(IFF-2)
                      COEFC = COEF_ALL(IFF-1)
                      COEFD = COEF_ALL(IFF)
                      FFU =  F_ALL(IFF-2)
                      FFC =  F_ALL(IFF-1)
                      FFD =  F_ALL(IFF)
                    ELSE
                      IU = IFF_ALL(IFF+1)
                      IC = IFF_ALL(IFF)
                      ID = IFF_ALL(IFF-1)
                      COEFU = COEF_ALL(IFF+1)
                      COEFC = COEF_ALL(IFF)
                      COEFD = COEF_ALL(IFF-1)
                      FFU =  F_ALL(IFF+1)
                      FFC =  F_ALL(IFF)
                      FFD =  F_ALL(IFF-1)
                    ENDIF

                     ! MIN MOD LIMITED VALUES AT BOUNDARIES
                     FU =  FOLD(IP,ITHETA,IU)*COEFU
                     FD  = FOLD(IP,ITHETA,ID)*COEFD
                     FC  = FOLD(IP,ITHETA,IC)*COEFC

                     FMIN = FC + SIGN(0.5D0,FD-FC) *
     &                          (DF-ABS(C_MIN)* DT_TMP(IP)) *
     &                   MIN(ABS(FU-FC)/(FFU-FFC),ABS(FC-FD)/(FFC-FFD))
!                     FMIN = FC

                    !UPSTREAM AND DOWNSTREAM POINTS MAX FLUX
                    IF (C_PLUS.GT.0.0) THEN
                      IU = IFF_ALL(IFF-1)
                      IC = IFF_ALL(IFF)
                      ID = IFF_ALL(IFF+1)
                      COEFU = COEF_ALL(IFF-1)
                      COEFC = COEF_ALL(IFF)
                      COEFD = COEF_ALL(IFF+1)
                      FFU =  F_ALL(IFF-1)
                      FFC =  F_ALL(IFF)
                      FFD =  F_ALL(IFF+1)
                    ELSE
                      IU = IFF_ALL(IFF+2)
                      IC = IFF_ALL(IFF+1)
                      ID = IFF_ALL(IFF)
                      COEFU = COEF_ALL(IFF+2)
                      COEFC = COEF_ALL(IFF+1)
                      COEFD = COEF_ALL(IFF)
                      FFU =  F_ALL(IFF+2)
                      FFC =  F_ALL(IFF+1)
                      FFD =  F_ALL(IFF)
                    ENDIF

                     ! MIN MOD LIMITED VALUES AT BOUNDARIES
                     FU =  FOLD(IP,ITHETA,IU)*COEFU
                     FD  = FOLD(IP,ITHETA,ID)*COEFD
                     FC  = FOLD(IP,ITHETA,IC)*COEFC

                     FPLUS = FC + SIGN(0.5D0,FD-FC) *
     &                          (DF-ABS(C_PLUS)* DT_TMP(IP))  *
     &                   MIN(ABS(FU-FC)/(FFU-FFC),ABS(FC-FD)/(FFC-FFD))
!                     FPLUS = FC

                    ! FLUX
                     FMIN  = C_MIN  * FMIN
                     FPLUS = C_PLUS * FPLUS

                     !UPDATED VALUE
                     FNEW(IP,ITHETA,IFF) = FOLD(IP,ITHETA,IFF) +
     &                  DTMP*(FMIN-FPLUS)
                   ENDIF
                  ENDDO
               ENDDO
            ENDDO

         CASE (3)
         ! IS THIS NEEDED
             WRITE (LU,*) 
     &        'SORRY, YOU WILL NEED TO IMPLEMENT THIS YOURSELF'
             CALL PLANTE(1)
         CASE DEFAULT
             WRITE (LU,*) 'ERROR: ADVECTION SCHEME ',ADV_SCH_F,
     &        ' NOT  IMPLEMENTED FOR DEPTH INDUCED REFRACTION'
             CALL PLANTE(1)
      END SELECT
      ENDDO !niter



!
!
!
      RETURN
      END
