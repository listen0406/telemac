!> @brief USER INITIALISES THE PHYSICAL PARAMETERS U
      SUBROUTINE USER_CONDIN_UV
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC2D
      USE TPXO
      USE OKADA
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
!
!-----------------------------------------------------------------------
!
      DO I=1,NPOIN
        U%R(I) = 0.0444D0
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
