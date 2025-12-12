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
      INTEGER I
!
!-----------------------------------------------------------------------
!     CONSTANT VELOCITY ALONG THE CHANNEL TO HAVE AN HOTSTART
!
      DO I=1,NPOIN
        IF(MESH%Y%R(I).LE.26.D0) THEN
          U%R(I)=0.85D0
          V%R(I)=0.D0
        ENDIF
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
