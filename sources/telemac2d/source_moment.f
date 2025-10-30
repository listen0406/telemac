!                   ************************
                    SUBROUTINE SOURCE_MOMENT
!                   ************************
!
     &(UA,YASMO)
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!>@brief    COMPUTES SOURCE TERMS FOR MOMENTUM EQUATION (CASE OF FINITE
!!          VOLUMES). ARE CONSIDERED:
!!           - FRICTION TERM.
!!           - CORIOLIS FORCE
!!           - ALL OTHER TERMS ARE COMPUTED BEFORE IN PROSOU
!
!>@history  R. ATA (EDF CHATOU LAB)
!!
!!        CREATION
!!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param  [in,out]  UA        (H,HU,HV) AT TN+1
!>@param  [in]      YASMO     LOGIC: IF YES CONIDER REMAINING FORCES
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
      USE BIEF
      USE INTERFACE_TELEMAC2D, EX_SOUMOM => SOURCE_MOMENT
      USE DECLARATIONS_TELEMAC2D, ONLY:CF,NPOIN,LT,NKFROT,SPHERI,
     &                            CORIOL,DT,FCOR,HN,QU,QV,
     &                            MESH,FU,FV,NONNEWTMODEL,
     &                            IMPCOR
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      LOGICAL, INTENT(IN)             :: YASMO
      DOUBLE PRECISION, INTENT(INOUT) :: UA(3,NPOIN)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, PARAMETER     :: PI = 4.D0*ATAN(1.D0)
      INTEGER                         :: IS
      DOUBLE PRECISION                :: WROT,CORIOLIS_PARAM
      DOUBLE PRECISION                :: QUN,QVN
      DOUBLE PRECISION                :: MATQ_II,MATQ_IJ,MATQ_DET    
!
!-----------------------------------------------------------------------
!
!     INITIALIZE LOCAL VARIABLES
      QUN = 0.D0
      QVN = 0.D0
      MATQ_IJ = 0.D0
      MATQ_II = 1.D0
!
!     CORIOLIS CONSTANT
      IF(CORIOL)THEN
!       SPHERICAL COORDINATES = YES
        IF(SPHERI)THEN
          WROT = 2.D0*PI/86164.D0
          CORIOLIS_PARAM = 2.D0*WROT
          IF(LT.EQ.1) THEN
            WRITE(LU,12)
          ENDIF
12        FORMAT(1X,'SOURCE_MOMENT : IN SPHERICAL COORDINATES, THE ',/,
     &           1X,'    CORIOLIS PARAMETER DEPENDS ON THE LATITUDE',/,
     &           1X,'    THE KEY WORD ''CORIOLIS COEFFICIENT''',/,
     &           1X,'    IS CONSEQUENTLY IGNORED.')
!       SPHERICAL COORDINATES = NO
        ELSE
          CORIOLIS_PARAM = FCOR
        ENDIF
      ENDIF
!
!     LOOP ON FINITE VOLUME CELLS
      DO IS =1,NPOIN
!
!       INITIALIZE QUN AND QVN
        QUN = UA(2,IS)
        QVN = UA(3,IS)
!
!       1- EXTERNAL FORCES, EXPLICIT (FROM PROSOU)
!       ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!       TODO : SEE IF SOME OF THE REMAINING TERMS CAN BE IMPLICITED
        IF(YASMO)THEN
          QUN = QUN + 0.5D0*DT*(HN%R(IS)+UA(1,IS))*FU%R(IS)
          QVN = QVN + 0.5D0*DT*(HN%R(IS)+UA(1,IS))*FV%R(IS)
        ENDIF
!
!       2-  FRICTION, SEMI-IMPLICIT
!       ~~~~~~~~~~~~~~~~~~~~~~~~~~~
        IF((HN%R(IS).LE.1.D-12).OR.
     &     (UA(1,IS).LE.1.D-12).OR.
     &     (CF%R(IS).LE.1.D-12)) THEN
          MATQ_II = 1.D0
        ELSE
!         FILLING DIAGONAL TERM OF THE KRAMER SYSTEM MATRIX I.E. MATQ_II
          IF(NKFROT%I(IS).NE.0) THEN
            MATQ_II = 1.D0 + CF%R(IS)*DT*SQRT(QU%R(IS)**2+QV%R(IS)**2)/
     &           (2.D0*HN%R(IS)*UA(1,IS))
          ELSE
            MATQ_II = 1.D0
            CF%R(IS) = 0.D0
          ENDIF
        ENDIF
!
!       3- NON NEWTONIAN, SEMI-IMPLICIT
!       ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        IF(NONNEWTMODEL.NE.0) THEN
          CALL NONNEWT_FV(IS,UA,MATQ_II)
        ENDIF
!
!       4- CORIOLIS, IMPLICIT OR SEMI-IMPLICIT
!       ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        IF(CORIOL)THEN
!         FILLING EXTRA DIAGONAL TERM OF THE KRAMER MATRIX
          MATQ_IJ  = CORIOLIS_PARAM*DT
          IF(SPHERI)THEN
            MATQ_IJ = MATQ_IJ*MESH%SINLAT%R(IS)
          ENDIF
          IF (IMPCOR.EQ.0) THEN
!           SEMI-IMPLICIT           
            QUN = QUN + 0.5D0*MATQ_IJ*QU%R(IS)
            QVN = QVN - 0.5D0*MATQ_IJ*QV%R(IS) 
          ENDIF
        ENDIF
!
!       5- UPDATE OF HU AND HV
!       ~~~~~~~~~~~~~~~~~~~~~~
!       - SOLUTION OF THE LINEAR SYSTEM: MATQ*QN+1 = QN
!       - IF NO CORIOLIS REDUCES TO : QN+1 = QN/MATQ_II
!
        IF(IMPCOR.EQ.0) THEN
!         SEMI-IMPLICIT FRICTION + SEMI-IMPLICIT CORIOLIS
          MATQ_DET = (0.5D0*MATQ_IJ)**2 + MATQ_II**2
          UA(2,IS) = (MATQ_II*QUN - 0.5D0*MATQ_IJ*QVN)/MATQ_DET
          UA(3,IS) = (MATQ_II*QVN + 0.5D0*MATQ_IJ*QUN)/MATQ_DET
        ELSE
!         SEMI-IMPLICIT FRICTION + IMPLICIT CORIOLIS
          MATQ_DET = MATQ_IJ**2 + MATQ_II**2
          UA(2,IS) = (MATQ_II*QUN - MATQ_IJ*QVN)/MATQ_DET
          UA(3,IS) = (MATQ_II*QVN + MATQ_IJ*QUN)/MATQ_DET
        ENDIF
!
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
