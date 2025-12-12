!> @brief USER INITIALISES THE PHYSICAL PARAMETERS U, V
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
      CALL OS('X=C     ',X=U,C=2.D0/3.D0)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
