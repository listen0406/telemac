!                    **********************
                     SUBROUTINE PROPA_THETA
!                    **********************
!
     & ( FNEW, CT, NDIRE , NPOIN2, IFF, NF, DT)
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
      USE DECLARATIONS_TOMAWAC, ONLY : PI,ADV_SCH_THETA

!      USE INTERFACE_TOMAWAC, EX_PROPA_SPEC => PROPA_SPEC
      IMPLICIT NONE
!
!.....VARIABLES IN ARGUMENT
!     """"""""""""""""""""
      INTEGER, INTENT(IN)            :: NF, NDIRE, NPOIN2, IFF
      DOUBLE PRECISION, INTENT(IN)   :: CT(NPOIN2,NDIRE,NF)
      DOUBLE PRECISION, INTENT(INOUT)   :: FNEW(NPOIN2,NDIRE,NF)

      DOUBLE PRECISION, INTENT(IN)   :: DT
!
!.....LOCAL VARIABLES
!     """""""""""""""""

      DOUBLE PRECISION :: C_MIN, C_PLUS, FPLUS, FMIN
      DOUBLE PRECISION :: FU,FD,FC,FB,DTMP, FMIN1, F0, FPLUS1
      INTEGER :: IMIN1, IPLUS1, IU,IC,ID
      INTEGER :: IP, ITHETA, I_ITER, N_ITERMAX
      DOUBLE PRECISION :: CFL,CFL2,  DTHETA

      DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:,:), SAVE :: FOLD
      DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:), SAVE :: DT_TMP
      INTEGER, ALLOCATABLE, DIMENSION(:), SAVE :: N_ITER
      LOGICAL, SAVE :: DEJA  = .FALSE.
      INTEGER :: IERR
      DOUBLE PRECISION :: N_ITERMEAN

      !NO REFRACTION
      IF (ADV_SCH_THETA.EQ.0) THEN
           RETURN
      ENDIF

      IF (.NOT.DEJA) THEN
         DEJA = .TRUE.
         ALLOCATE (FOLD(NPOIN2,NDIRE),STAT=IERR)
         CALL CHECK_ALLOCATE(IERR,'PROPA_SPEC:FOLD')
         ALLOCATE (DT_TMP(NPOIN2),STAT=IERR)
         CALL CHECK_ALLOCATE(IERR,'PROPA_SPEC:DT_TMP')
         ALLOCATE (N_ITER(NPOIN2),STAT=IERR)
         CALL CHECK_ALLOCATE(IERR,'PROPA_SPEC:N_ITER')
      ENDIF

      DTHETA = 2.0D0*PI/DBLE(NDIRE)

!     DETERMINE MAXIMUM TIME STEP FOR PROPAGATION OF THETA

      DT_TMP = MAXVAL(ABS(CT(:,:,IFF)),2)
      N_ITER = MAX(CEILING(DT_TMP*DT/DTHETA),1)
      N_ITERMAX = MAXVAL(N_ITER)
      DT_TMP = DT/DBLE(N_ITER)
      N_ITERMEAN = DBLE(SUM(N_ITER))/DBLE(SIZE(N_ITER))



!      WRITE (LU,*) 'REFRACTION IN ',N_ITERMEAN, N_ITERMAX,
!     &   ' ITERATIONS',IFF
      DO I_ITER = 1,N_ITERMAX

        DO ITHETA=1,NDIRE
          DO IP=1,NPOIN2
             FOLD(IP,ITHETA) = FNEW(IP,ITHETA,IFF)
          ENDDO
        ENDDO

!     COMPUTATION IN THETA SPACE (DEPTH INDUCED REFRACTION)
      SELECT CASE (ADV_SCH_THETA)

         CASE (0)
         !(NO REFRACTION)
         CASE (1)
         !EXPLICIT  (1TH ORDER UPWIND SCHEME)

            DO ITHETA=1,NDIRE
              !UPSTREAM AND DOWNSTREAM POINTS, USING PERIDDICITY
               IMIN1  = MODULO(ITHETA-2,NDIRE)+1
               IPLUS1 = MODULO(ITHETA,NDIRE)+1
               DO IP=1,NPOIN2
                  IF (I_ITER.LE.N_ITER(IP)) THEN
                    DTMP   = DT_TMP(IP)/DTHETA
                    C_MIN  = 0.5*(CT(IP,IMIN1,IFF) +CT(IP,ITHETA,IFF))
                    C_PLUS = 0.5*(CT(IP,IPLUS1,IFF)+CT(IP,ITHETA,IFF))
                     !FLUXES
                     FPLUS = FOLD(IP,IPLUS1) * (MIN(C_PLUS,0.0D0)) +
     &                       FOLD(IP,ITHETA) * (MAX(C_PLUS,0.0D0))
                     FMIN  = FOLD(IP,ITHETA) * (MIN(C_MIN,0.0D0)) +
     &                       FOLD(IP,IMIN1)  * (MAX(C_MIN,0.0D0))
                     !UPDATE
                     FNEW(IP,ITHETA,IFF) = FOLD(IP,ITHETA) +
     &                  DTMP*(FMIN - FPLUS)
                  ENDIF
               ENDDO !ip
            ENDDO !itheta
         CASE (2)
         !EXPLICIT UNO (2TH ORDER SCHEME)
           DO ITHETA=1,NDIRE
                !UPSTREAM AND DOWNSTREAM POINTS, USING PERIDDICITY
                IMIN1  = MODULO(ITHETA-2,NDIRE)+1
                IPLUS1 = MODULO(ITHETA  ,NDIRE)+1
                DO IP=1,NPOIN2
                   IF (I_ITER.LE.N_ITER(IP)) THEN
                    DTMP = DT_TMP(IP)/DTHETA
                    C_MIN  = 0.5*(CT(IP,IMIN1 ,IFF)+CT(IP,ITHETA,IFF))
                    C_PLUS = 0.5*(CT(IP,IPLUS1,IFF)+CT(IP,ITHETA,IFF))

                    !UPSTREAM AND DOWNSTREAM POINTS MIN FLUX
                    IF (C_MIN.GT.0.0) THEN
                      IU =  MODULO(ITHETA-3,NDIRE)+1
                      IC =  MODULO(ITHETA-2,NDIRE)+1
                      ID =  ITHETA
                    ELSE
                      IU =  MODULO(ITHETA,NDIRE)+1
                      IC =  ITHETA
                      ID =  MODULO(ITHETA-2,NDIRE)+1
                    ENDIF

                     ! MIN MOD LIMITED VALUES AT BOUNDARIES
                     FU =  FOLD(IP,IU)
                     FD  = FOLD(IP,ID)
                     FC  = FOLD(IP,IC)
                     CFL = ABS(DT_TMP(IP)*C_MIN/DTHETA)

                     FMIN = FC + SIGN(0.5D0,FD-FC) *(1.0D0-CFL) *
     &                  MIN(ABS(FU-FC),ABS(FC-FD))

                    !UPSTREAM AND DOWNSTREAM POINTS MAX FLUX
                    IF (C_PLUS.GT.0.0) THEN
                      IU =  MODULO(ITHETA-2,NDIRE)+1
                      IC =  ITHETA
                      ID =  MODULO(ITHETA,NDIRE)+1
                    ELSE
                      IU =  MODULO(ITHETA+1,NDIRE)+1
                      IC =  MODULO(ITHETA,NDIRE)+1
                      ID =  ITHETA
                    ENDIF

                     ! MIN MOD LIMITED VALUES AT BOUNDARIES
                     FU =  FOLD(IP,IU)
                     FD  = FOLD(IP,ID)
                     FC  = FOLD(IP,IC)
                     CFL = ABS(DT_TMP(IP)*C_PLUS/DTHETA)

                     FPLUS = FC + SIGN(0.5D0,FD-FC) *(1.0D0-CFL) *
     &                  MIN(ABS(FU-FC),ABS(FC-FD))

                    ! FLUX
                     FMIN  = C_MIN  * FMIN
                     FPLUS = C_PLUS * FPLUS

                     !UPDATED VALUE
                     FNEW(IP,ITHETA,IFF) = FOLD(IP,ITHETA) +
     &                  DTMP*(FMIN-FPLUS)

                   ENDIF
                  ENDDO
            ENDDO
         CASE (3)
         !EXPLICIT UQ (3TH ORDER ULTIMATE QUICKEST SCHEME)


               DO ITHETA=1,NDIRE
                  !UPSTREAM AND DOWNSTREAM POINTS, USING PERIODICITY
                  IMIN1  = MODULO(ITHETA-2,NDIRE)+1
                  IPLUS1 = MODULO(ITHETA  ,NDIRE)+1
                  DO IP=1,NPOIN2
                   IF (I_ITER.LE.N_ITER(IP)) THEN
                    DTMP = DT_TMP(IP)/DTHETA
                    C_MIN  = 0.5*(CT(IP,IMIN1 ,IFF)+CT(IP,ITHETA,IFF))
                    C_PLUS = 0.5*(CT(IP,IPLUS1,IFF)+CT(IP,ITHETA,IFF))


                   ! LIMITING VALUES BASED ON FLOW DIRECTION
                    IF (C_MIN.GT.0.0) THEN
                      IU =  MODULO(ITHETA-3,NDIRE)+1
                      IC =  MODULO(ITHETA-2,NDIRE)+1
                      ID = ITHETA
                    ELSE
                      IU =  MODULO(ITHETA  ,NDIRE)+1
                      IC =  ITHETA
                      ID =  MODULO(ITHETA-2,NDIRE)+1
                    ENDIF

                     FU =  FOLD(IP,IU)
                     FD  = FOLD(IP,ID)
                     FC  = FOLD(IP,IC)
                     FMIN1 = FOLD(IP,IMIN1)
                     FPLUS1 = FOLD(IP,IPLUS1)
                     F0 = FOLD(IP,ITHETA)
                     !Sign is important
                     CFL = (DT_TMP(IP)*C_MIN/DTHETA)

                     !INTERPOLATION AT THE BOUNDARY
                     CFL2 = (FU-2.0D0*FC+FD)
                     FB = 0.5D0*( (1.0D0+CFL)*FMIN1 + (1.0D0-CFL)*F0) -
     &                  (1.0D0-CFL**2)/6.0D0 *CFL2

                     !LIMITED VALUES
                     IF ((FC.GE.FD.AND.FC.LE.FU) .OR.
     &                   (FC.LE.FD.AND.FC.GE.FU)) THEN
!                       CFL = SIGN(1.0D0/MAX(ABS(CFL),1D-9),CFL)
                       CFL = 1.0D0/MAX(ABS(CFL),1D-9)
                       IF (FD.GT.FU) THEN
!                         FB = MAX(MIN(FB,FD),FC)
!                         FB = MIN(FB,FU + (FC-FU)*CFL)
                         FB = MAX(FB,FC)
                         FB = MIN(FB,FD,FU +(FC-FU)*CFL)
                       ELSE
!                         FB = MIN(MAX(FB,FD),FC)
!                         FB = MAX(FB,FU + (FC-FU)*CFL)
                         FB = MIN(FB,FC)
                         FB = MAX(FB,FD,FU +(FC-FU)*CFL)
                       ENDIF
                     ELSE
                       FB = FC
                     ENDIF
                     !FLUX
                     FMIN  = C_MIN*FB
!-----------------------------------------------------------------------
                   ! LIMITING VALUES BASED ON FLOW DIRECTION
                    IF (C_PLUS.GT.0.0) THEN
                      IU =  MODULO(ITHETA-2,NDIRE)+1
                      IC =  ITHETA
                      ID =  MODULO(ITHETA  ,NDIRE)+1
                    ELSE
                      IU =  MODULO(ITHETA+1  ,NDIRE)+1
                      IC =  MODULO(ITHETA  ,NDIRE)+1
                      ID =  ITHETA
                    ENDIF

                     FU =  FOLD(IP,IU)
                     FD  = FOLD(IP,ID)
                     FC  = FOLD(IP,IC)
                     CFL = (DT_TMP(IP)*C_PLUS/DTHETA)

                     !INTERPOLATION AT THE BOUNDARY
                     CFL2 = (FU-2.0D0*FC+FD)
                     FB = 0.5D0*( (1.0D0+CFL)*F0 + (1.0D0-CFL)*FPLUS1) -
     &                  (1.0D0-CFL**2)/6.0D0 *CFL2

                     !LIMITED VALUES
                     IF ((FC.GE.FD.AND.FC.LE.FU) .OR.
     &                   (FC.LE.FD.AND.FC.GE.FU)) THEN
!                       CFL = SIGN(1.0D0/MAX(ABS(CFL),1D-9),CFL)
                       CFL = 1.0D0/MAX(ABS(CFL),1D-9)
                       IF (FD.GT.FU) THEN
!                         FB = MAX(MIN(FB,FD),FC)
!                         FB = MIN(FB,FU + (FC-FU)*CFL)
                         FB = MAX(FB,FC)
                         FB = MIN(FB,FD,FU +(FC-FU)*CFL)
                       ELSE
!                         FB = MIN(MAX(FB,FD),FC)
!                         FB = MAX(FB,FU + (FC-FU)*CFL)
                         FB = MIN(FB,FC)
                         FB = MAX(FB,FD,FU +(FC-FU)*CFL)
                       ENDIF
                     ELSE
                       FB = FC
                     ENDIF
                     !FLUX
                     FPLUS  = C_PLUS*FB

                     !UPDATED VALUE

                     FNEW(IP,ITHETA,IFF) = FOLD(IP,ITHETA) +
     &                  DTMP*(FMIN-FPLUS)
                    ENDIF
                  ENDDO
            ENDDO

         CASE DEFAULT
             WRITE (LU,*) 'ERROR: ADVECTION SCHEME ',ADV_SCH_THETA,
     &        ' NOT  IMPLEMENTED FOR DEPTH INDUCED REFRACTION'
             CALL PLANTE(1)
      END SELECT

      ENDDO ! N_ITER


!
!
!
      RETURN
      END
