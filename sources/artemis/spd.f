!> @brief COMPUTES THE ENERGY DENSITY BASED ON GODA.
!!
!! @par Reference
!! "RANDOM SEA AND DESIGN OF MARITIME STRUCTURES",
!! UNIVERSITY OF TOKYO PRESS - 1985
!!
!! @verbatim
!! SPD(TETA) = COS( (TETA)/2 )**(2*EXPO)
!! WHERE TETA IS THE WAVE PROPAGATION ANGLE
!!       (THE MAIN PROPAGATION DIRECTION IS TETA=0)
!!       EXPO IS AN EXPONENT SPECIFIED BY THE USER
!! @endverbatim
!!
!! @param[in]     TETA ANGLE FOR CONSIDERED WAVE PROPAGATION
      DOUBLE PRECISION FUNCTION SPD
     &(TETA)
!
      USE INTERFACE_ARTEMIS, EX_SPD => SPD
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_ARTEMIS, ONLY: EXPO, DEGRAD
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-
!
      DOUBLE PRECISION, INTENT(IN) :: TETA
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-
!
!
      INTRINSIC COS
!
!-----------------------------------------------------------------------
!
!      EXPO=10.
      SPD = COS ( TETA*DEGRAD / 2.D0 )**(2*EXPO)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
