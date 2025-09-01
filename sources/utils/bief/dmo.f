!> @brief COMPUTES AN ANGLE MODULO 2PI.
!!
!! @param[in]     T THE ANGLE
      DOUBLE PRECISION FUNCTION DMO
     &(T)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN) :: T
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION D
      INTRINSIC ACOS,MOD
!
!---------------------------------------------------------------
!
      D = MOD(T,360.D0)
      IF (D.LT.0.D0) D=D+360.D0
      DMO = D * ACOS (-1.D0) / 180.D0
!
!---------------------------------------------------------------
!
      RETURN
      END
