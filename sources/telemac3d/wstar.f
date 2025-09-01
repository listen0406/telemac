!> @brief COMPUTES HW* AT EACH NODE WITH THE HELP OF HW*
!!        AT EACH LEVEL.
!!
!! @param[in,out] WS     DEPTH * WSTAR GIVEN PER POINT
!! @param[in]     HWSTAR DELTAZ * WSTAR GIVEN PER LAYER
!! @param[in]     Z      ELEVATION OF REAL 3D MESH POINTS
!! @param[in]     NPOIN2 NUMBER OF POINTS IN 2D
!! @param[in]     NPLAN  NUMBER OF PLANES IN THE 3D MESH OF PRISMS
      SUBROUTINE WSTAR
     & (WS,HWSTAR,Z,NPOIN2,NPLAN)
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ),    INTENT(IN   ) :: HWSTAR
      TYPE(BIEF_OBJ),    INTENT(INOUT) :: WS
      DOUBLE PRECISION,  INTENT(IN   ) :: Z(*)
      INTEGER,           INTENT(IN   ) :: NPOIN2,NPLAN
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,IAD,IPLAN
      DOUBLE PRECISION :: HH
      DOUBLE PRECISION, PARAMETER :: EPSH = 1.D-2
!
!-----------------------------------------------------------------------
!
!     INITIALISES TO 0.D0
!     WILL REMAIN FOR BOTTOM, FREE SURFACE, AND TIDAL FLATS WITH
!     DEPTH LESS THAN A MINIMUM
!
      DO I=1,NPOIN2*NPLAN
        WS%R(I)=0.D0
      ENDDO
!
!     INTERMEDIATE LEVELS
!
      IF(NPLAN.GT.2) THEN
!
        DO I=1,NPOIN2
          HH=Z(I+(NPLAN-1)*NPOIN2)-Z(I)
          IF(HH.GT.EPSH) THEN
            DO IPLAN = 2,NPLAN-1
              IAD=(IPLAN-1)*NPOIN2+I
              WS%R(IAD) = (HWSTAR%R(IAD)+HWSTAR%R(IAD-NPOIN2))*0.5D0
            ENDDO
          ENDIF
        ENDDO
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
