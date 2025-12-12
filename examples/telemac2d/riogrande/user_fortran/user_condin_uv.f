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
      CALL OS('X=C     ', X=U, C=0.25D0/(0.6D0*1.1D0))
!
!-----------------------------------------------------------------------
!
      RETURN
      END
