!> @brief USER INITIALISES THE PHYSICAL PARAMETERS
      SUBROUTINE USER_CONDIN
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC2D
      USE TPXO
      USE OKADA
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
      INTEGER I
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DO I=1,NPOIN
        VISC%R(I) = (X(I)/20.D0)*PROPNU
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
