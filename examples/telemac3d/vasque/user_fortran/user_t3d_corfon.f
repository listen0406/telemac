!> @brief USER MODIFIES THE BOTTOM TOPOGRAPHY.
!!
!! @param[in,out] SZF    STRUCTURE OF ZF
!! @param[in,out] ST1    STRUCTURE OF T1
!! @param[in,out] ST2    STRUCTURE OF T2
!! @param[in,out] ZF     ELEVATION OF BOTTOM
!! @param[in,out] T1     WORK ARRAY
!! @param[in,out] T2     WORK ARRAY
!! @param[in]     X      MESH COORDINATE
!! @param[in]     Y      MESH COORDINATE
!! @param[in,out] PRIVE  BLOCK OF PRIVATE ARRAYS FOR USER
!! @param[in]     NPOIN2 NUMBER OF 2D POINTS
!! @param[in]     LISFON NUMBER OF SMOOTHINGS REQUIRED
!! @param[in]     MSK    IF YES, THERE ARE MASKED ELEMENTS
!! @param[in]     MASKEL MASK OF ELEMENTS
!! @param[in,out] MATR2D WORK MATRIX IN 2DH
!! @param[in,out] MESH2D 2D MESH
!! @param[in]     S      VOID STRUCTURE
      SUBROUTINE USER_T3D_CORFON
     &(SZF, ST1, ST2, ZF, T1, T2, X, Y, PRIVE, NPOIN2,
     & LISFON, MSK, MASKEL, MATR2D, MESH2D, S)
!
      USE BIEF
!
      USE DECLARATIONS_TELEMAC3D, ONLY: MESH3D
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPOIN2, LISFON
      LOGICAL, INTENT(IN) :: MSK
      TYPE (BIEF_OBJ), INTENT(INOUT) :: SZF, ST1, ST2
      DOUBLE PRECISION, DIMENSION(NPOIN2), INTENT(INOUT) :: ZF, T1, T2
      DOUBLE PRECISION, DIMENSION(NPOIN2), INTENT(IN) :: X,Y
      TYPE (BIEF_OBJ),  INTENT(INOUT) :: PRIVE
      TYPE (BIEF_OBJ),  INTENT(IN)    :: MASKEL
      TYPE (BIEF_OBJ),  INTENT(INOUT) :: MATR2D
      TYPE (BIEF_MESH), INTENT(INOUT) :: MESH2D
      TYPE (BIEF_OBJ),  INTENT(IN)    :: S
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,IM,JM,J,POS_LOC
      DOUBLE PRECISION EIKON
!
!-----------------------------------------------------------------------
!
      IM = 47
      JM = 10
!
!  VARIANTE FOND EN PENTE RECTILIGNE + CUVETTE
!
      DO I=1,IM
        DO J=1,JM
!         PENTE RECTILIGNE
          POS_LOC = GLOBAL_TO_LOCAL_POINT(I+(J-1)*IM,MESH3D)
!
!         NOTE JMH: THIS IS VERY HEAVY, THERE SHOULD BE A
!                   FORMULA FUNCTION OF X.
!
          IF(POS_LOC.GT.0) THEN
            ZF(POS_LOC) = -0.6D0+0.46D0*FLOAT(I-1)/FLOAT(IM-1)
!           BOSSE GAUSSIENNE
            IF(I.GT.9.AND.I.LT.29) THEN
              EIKON = -(I-19)**2/20.D0
              ZF(POS_LOC) = ZF(POS_LOC) + 0.1D0*EXP(EIKON)
            ENDIF
          ENDIF
        ENDDO
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
