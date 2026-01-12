!> @brief USER INITIALISES THE GAIA FRICTION COEFFICIENT
      SUBROUTINE USER_CFGA
     &(CFGA)
!
      USE BIEF
      USE DECLARATIONS_TELEMAC2D
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ),    INTENT(INOUT):: CFGA
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION TIERS
      INTEGER I
!
!-----------------------------------------------------------------------
!
      TIERS = 1.D0/3.D0
      DO I=1,NPOIN
        CFGA%R(I) = 2.D0*GRAV/85.D0**2/HN%R(I)**TIERS
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
