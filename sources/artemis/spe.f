!> @brief COMPUTES THE ENERGY DENSITY BASED ON GODA.
!!
!! @par Reference
!! "RANDOM SEA AND DESIGN OF MARITIME STRUCTURES",
!! UNIVERSITY OF TOKYO PRESS - 1985
!!
!! @param[in]     F FREQUENCY FOR WHICH ENERGY DENSITY IS CALCULATED
      DOUBLE PRECISION FUNCTION SPE
     &(F)
!
      USE INTERFACE_ARTEMIS, EX_SPE => SPE
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_ARTEMIS, ONLY: FP,GAM,DELTA
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN) :: F
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION SIGMA
!
      INTRINSIC EXP
!
!-----------------------------------------------------------------------
!
      IF (F.LE.FP) THEN
        SIGMA = 0.07D0
      ELSE
        SIGMA = 0.09D0
      ENDIF
!
!     DELTA IS COMPUTED IN PERALE TO AVOID ESTIMATING WITH EVERY CALL TO SPE
!
      IF ( F.GE.1.D-4*FP) THEN
        SPE = DELTA/F**5 * EXP(-1.25D0*(FP/F)**4) *
     &         GAM** ( EXP( -0.5D0*( ( (F-FP)/(SIGMA*FP) ) **2 ) ) )
      ELSE
        SPE = 0D0
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
