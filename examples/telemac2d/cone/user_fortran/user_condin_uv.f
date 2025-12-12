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
      INTEGER IPOIN
!
!-----------------------------------------------------------------------
!
      DO IPOIN=1,NPOIN
        U%R(IPOIN) = -(Y(IPOIN)-10.0D0)
        V%R(IPOIN) =  (X(IPOIN)-10.0D0)
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
