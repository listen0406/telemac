!> @brief USER INITIALISES THE PHYSICAL PARAMETERS H
      SUBROUTINE USER_CONDIN_H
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
      INTEGER K
!
!-----------------------------------------------------------------------
!
      DO K = 1,NPOIN
        H%R(K) = 0.D0
        IF(ZF%R(K).LE.5.D0) THEN
          H%R(K) = 5.D0 - ZF%R(K)
        ENDIF
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
