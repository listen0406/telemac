!                   *******************
                    SUBROUTINE PROPA_2D
!                   *******************
!
     &(F,     ELT,    ETA,   FRE,   NPOIN3, NPOIN2,
     & NDIRE, NF, COURAN, TRA01)
!
!***********************************************************************
! TOMAWAC   V7P0
!***********************************************************************
!
!brief    ADVECTION STEP.
!+                INTERPOLATES AT THE FOOT OF THE CHARACTERISTICS.
!
!history  F. MARCOS (LNH)
!+        05/12/95
!+        V1P0
!+
!
!history  N.DURAND (HRW), S.E.BOURBAN (HRW)
!+        13/07/2010
!+        V6P0
!+   Translation of French comments within the FORTRAN sources into
!+   English comments
!
!history  N.DURAND (HRW), S.E.BOURBAN (HRW)
!+        21/08/2010
!+        V6P0
!+   Creation of DOXYGEN tags for automated documentation and
!+   cross-referencing of the FORTRAN sources
!
!history  G.MATTAROLO (EDF - LNHE)
!+        23/06/2011
!+        V6P1
!+   Translation of French names of the variables in argument
!
!history  J-M HERVOUET (EDF LAB, LNHE)
!+        25/11/2014
!+        V7P0
!+   Bug corrected: size of array WSHZ for POST_INTERP was not correct
!+   in the call, as TRA01(1,2), TRA01(1,4) was needed.
!+   Moreover the real size of TRA01 is (NPOIN3,6), not (NPOIN3,8), see
!+   point_tomawac.f. Intent completed.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| B              |-->| JACOBIAN TO TRANSFORM N(KX,KY) INTO F(FR,TETA)
!| COURAN         |-->| LOGICAL INDICATING IF THERE IS A CURRENT
!| ELT            |-->| NUMBERS OF THE ELEMENTS 2D OF THE
!|                |   | POINTS TO BE ADVECTED
!| ETA            |-->| NUMBERS OF THE LAYERS OF THE
!|                |   | POINTS TO BE ADVECTED
!| F              |<->| WAVE ACTION DENSITY OR VARIANCE DENSITY
!|                |   | DIRECTIONAL SPECTRUM
!| FRE            |-->| NUMBER OF THE FREQUENCIES OF THE
!|                |   | POINTS TO BE ADVECTED
!| IKLE_EXT       |-->| TRANSITION BETWEEN LOCAL AND GLOBAL NUMBERING
!|                |   | OF THE 2D MESH (IN AN EXTENDED FORM)
!| NF             |-->| NUMBER OF FREQUENCIES
!| NDIRE          |-->| NUMBER OF DIRECTIONS
!| NPOIN2         |-->| NUMBER OF POINTS IN 2D MESH
!| NPOIN3         |-->| NPOIN2*NDIRE
!| SHF            |-->| BARYCENTRIC COORDINATES ALONG F OF THE
!|                |   | NODES IN THEIR ASSOCIATED FREQUENCIES "FRE"
!| SHP            |-->| BARYCENTRIC COORDINATES OF THE NODES IN
!|                |   | THEIR ASSOCIATED 2D ELEMENT "ELT"
!| SHZ            |-->| BARYCENTRIC COORDINATES ALONG TETA OF THE
!|                |   | NODES IN THEIR ASSOCIATED LAYER "ETA"
!| TRA01          |<->| WORK TABLE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE INTERFACE_TOMAWAC, EX_PROPA => PROPA
      USE STREAMLINE, ONLY : POST_INTERP
      USE DECLARATIONS_TOMAWAC, ONLY : SSHP1, SSHZ, SSHF, T3_01, T3_02,
     &     ITR01, IKLE_EXT, ISUB, MESH3D, SF, CT, NELEM2,NSADV,
     &     SHOALING,NSPROP,TSOU,TRA39,SRC_SHOAL,  CF, DT,SBREK,
     &     UPDATE_CHAR, LIFBOR,NBOR, NPTFR
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC, ONLY : KENT
      USE INTERFACE_PARALLEL, ONLY : P_IMAX
      IMPLICIT NONE

!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPOIN3,NPOIN2,NDIRE,NF
!
      DOUBLE PRECISION, INTENT(INOUT) :: F(NPOIN2,NDIRE,NF)
      DOUBLE PRECISION, INTENT(INOUT) :: TRA01(NPOIN3,NF)
      INTEGER, INTENT(INOUT) :: ELT(NPOIN3,NF),ETA(NPOIN3,NF)
      INTEGER, INTENT(INOUT) :: FRE(*)
      LOGICAL, INTENT(IN)            :: COURAN
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IFF,IDIRE, ITMP,IPOIN,ITER,ITER2, IERR, IELEM,IELEM3
      INTEGER :: SIZ_ISUB, SIZ_FRE, JF_ISUB, JF_FRE
      INTEGER, ALLOCATABLE :: TMP_ISUB(:)
      
!-----------------------------------------------------------------------

      TYPE (BIEF_OBJ), SAVE :: FIN2D
      LOGICAL, SAVE :: DEJA = .FALSE.
      DOUBLE PRECISION :: DTLOC
      
      !TO IGNORE UNUSED DATA
      DOUBLE PRECISION, DIMENSION(:), ALLOCATABLE, SAVE :: MAXARR
      DOUBLE PRECISION, DIMENSION(:), ALLOCATABLE, SAVE :: MAXARR_LOC
      DOUBLE PRECISION, PARAMETER :: THRESHOLD = 1.0D-6
      
      INTEGER, SAVE :: NELEM3
      INTEGER :: UPDATE_MODE
      INTEGER :: NELMAX
      INTEGER, DIMENSION(:,:),SAVE, ALLOCATABLE :: IKLE3
      INTEGER, POINTER, DIMENSION(:,:) :: IKLE_EXT_P
      
      INTEGER :: NROBC,N, IPTFR
      DOUBLE PRECISION, ALLOCATABLE, SAVE :: FBOR(:,:,:)
      
!
!----------------------------------------------------------------------
!

      IF (.NOT.DEJA) THEN
         DEJA = .TRUE.
         CALL BIEF_ALLVEC(1,FIN2D ,'FIN2D ',41 , 1 , 1 ,MESH3D)
         ALLOCATE(MAXARR(NDIRE*NF),STAT=IERR)
         CALL CHECK_ALLOCATE(IERR,'PROPA_2D::MAXARR')
         ALLOCATE(MAXARR_LOC(NDIRE*NF),STAT=IERR)
         CALL CHECK_ALLOCATE(IERR,'PROPA_2D::MAXARR_LOC')

         IF (NCSIZE.GT.1) THEN
            NELMAX = P_IMAX(NELEM2)
         ELSE
            NELMAX = NELEM2
         ENDIF
         NELEM3 = NELMAX*NDIRE
         IKLE_EXT_P(1:NELMAX,1:3) => IKLE_EXT%I
         ALLOCATE(IKLE3(NELEM3,3),STAT=IERR)
         CALL CHECK_ALLOCATE(IERR,'PROPA_2D::IKLE3')
         DO IDIRE = 1,NDIRE
           DO IELEM = 1,NELEM2!NELMAX
              IELEM3 = IELEM+(IDIRE-1)*NELEM2
              ITMP   = (IDIRE-1)*NPOIN2
              IKLE3(IELEM3,1) = IKLE_EXT_P(IELEM,1)+ITMP
              IKLE3(IELEM3,2) = IKLE_EXT_P(IELEM,2)+ITMP
              IKLE3(IELEM3,3) = IKLE_EXT_P(IELEM,3)+ITMP
           ENDDO
         ENDDO
         !OBC
         NROBC = COUNT(LIFBOR.EQ.KENT)
         ALLOCATE(FBOR(NROBC,NDIRE,NF))
      ENDIF
!
!----------------------------------------------------------------------

!
!     NOW FREQUENCY PER FREQUENCY
!
!     DTLOC IS USED OUTSIDE ITER2 LOOP. SO ONLY DVIDE BY NSPROP
      DTLOC = DT/DBLE(NSPROP)
      
      ! store obc
      N = 0
      DO IPTFR =1,NPTFR
         IF (LIFBOR(IPTFR).EQ.KENT) THEN
           N = N+1
           DO IFF=1,NF
             DO  IDIRE = 1,NDIRE
               FBOR(N,IDIRE,IFF) = F(NBOR(IPTFR),IDIRE,IFF)
             ENDDO
           ENDDO
         ENDIF
      ENDDO

      DO ITER=1,NSPROP
        DO IFF=1,NF
          IF(NCSIZE.GT.1) THEN
            SIZ_ISUB = NPOIN3
            JF_ISUB = IFF
          ELSE
            SIZ_ISUB = 1
            JF_ISUB = 1
          ENDIF
          SIZ_FRE = 1
          JF_FRE = 1
          ! Memory optimisation (intel debug)

          !TODO, WRITE A NEW POST_INTERP (FOR 2D)

          ALLOCATE(TMP_ISUB(SIZ_ISUB))
          TMP_ISUB = ISUB((JF_ISUB-1)*SIZ_ISUB+1:JF_ISUB*SIZ_ISUB)
          !todo: CHANGE

          DO ITER2 = 1,NSADV
            !determine whether streamline weights noeed to be updated in parallel
            IF (UPDATE_CHAR.AND.ITER2.EQ.1.AND.ITER.EQ.1) THEN
                UPDATE_MODE = 1
            ELSE
                UPDATE_MODE = 2
            ENDIF
            FIN2D%R=>SF%R((IFF-1)*NPOIN3+1:IFF*NPOIN3)

            CALL POST_INTERP(FIN2D,T3_02,SSHP1%ADR(IFF)%P%R,
     &                   SSHZ%ADR(IFF)%P%R,SSHF%ADR(IFF)%P%R,
     &                   IKLE3,NELEM3,1,
     &                   NPOIN2,ELT(1,IFF),ETA(1,IFF),
     &                   FRE((JF_FRE-1)*SIZ_FRE+1:JF_FRE*SIZ_FRE),
     &                   TMP_ISUB,
!                         CHANGED 41 TO 11. In this way, 2d streamlining is done.
!                         The coordinate numbering was already changed in prepo_2d
     &                   3,NDIRE,11,NPOIN3,
     &                   NPOIN2,TRA01,TRA01(1,4),
     &                   T3_01%R,ITR01(1:NPOIN3),
     &                   ITR01(NPOIN3+1:2*NPOIN3),
     &                   ITR01(2*NPOIN3+1:3*NPOIN3),
     &                   NPOIN3,
     &                   .FALSE.,
!                         PERIODICITY
     &                   .FALSE.,
!                         4D
     &                    UPDATE_MODE,IFF)
!                         STORE CHARACTERISTICS
!
            IF(NCSIZE.GT.1) CALL PARCOM(T3_02,1,MESH3D)

  !         COPY DATA BACK. INCLUDE SHALING IF NEEDED
            IF (SHOALING) THEN
              DO IDIRE = 1,NDIRE
                 DO IPOIN = 1,NPOIN2
                   ITMP= IPOIN+(IDIRE-1)*NPOIN2
                   F(IPOIN,IDIRE,IFF) =
     &               MAX(T3_02%R(ITMP) *
     &                    SRC_SHOAL%R(ITMP+(IFF-1)*NPOIN3),0.0D0)
                 ENDDO
              ENDDO  !i_theta
              N = 0
              DO IPTFR =1,NPTFR
                 IF (LIFBOR(IPTFR).EQ.KENT) THEN
                   N = N+1
                   DO  IDIRE = 1,NDIRE
                     F(NBOR(IPTFR),IDIRE,IFF) = FBOR(N,IDIRE,IFF)
                   ENDDO
                 ENDIF
              ENDDO              
            ELSE
              DO IDIRE = 1,NDIRE
                 DO IPOIN = 1,NPOIN2
                    ITMP= IPOIN+(IDIRE-1)*NPOIN2
                    F(IPOIN,IDIRE,IFF) = MAX(T3_02%R(ITMP),0.0D0)
                 ENDDO
              ENDDO  !i_theta
            ENDIF
          ENDDO   !iter2
          DEALLOCATE(TMP_ISUB)          


!         REFRACTION DUE TO DEPTH
          CALL PROPA_THETA(F, CT, NDIRE , NPOIN2, IFF, NF, DTLOC)
        ENDDO ! IFF


        !REFRACTION DUE TO CURRENTS

        IF (COURAN) THEN
           CALL PROPA_F(F, CF, NDIRE , NPOIN2, NF, DTLOC)
        ENDIF

        !SMALL SCALE PROCESSES (BREAKING/TRIADS)
        IF (TSOU) THEN
           CALL BREAKDEP(F, NF, NDIRE, NPOIN2, TRA39, DTLOC)
        ENDIF

      ENDDO !ITER

!
!-----------------------------------------------------------------------
!
      RETURN
      END

