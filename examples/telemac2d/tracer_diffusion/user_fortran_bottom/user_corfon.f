!> @brief MODIFIES THE BOTTOM TOPOGRAPHY.
      SUBROUTINE USER_CORFON
!
      USE BIEF
      USE DECLARATIONS_TELEMAC2D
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
        ZF%R(I) = X(I)/18.D0
!
      ENDDO
      RETURN
      END
