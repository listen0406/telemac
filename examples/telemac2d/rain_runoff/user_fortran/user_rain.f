!> @brief SPATIALIZATION OF THE RAIN.
      SUBROUTINE USER_RAIN
!
      USE BIEF
      USE DECLARATIONS_TELEMAC2D
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
      INTEGER I
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DO I=1,NPOIN
        IF(X(I).LE.0.96) PLUIE%R(I)=0.D0
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
