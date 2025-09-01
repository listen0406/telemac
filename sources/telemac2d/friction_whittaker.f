!> @brief COMPUTES FRICTION COEFFICIENT FOR SUBMERGED AND NON-SUBMERGED
!!        VEGETATION FROM PARAMETERS WITH WHITTAKER (2015) APPROACH
!!
!! @param[in]     VA    VELOCITY
!! @param[in]     HA    WATER DEPTH
!! @param[in]     CD0   REFERENCE DRAG COEFFICIENT (RIGID)
!! @param[in]     AP0   RIGID PROJECTED AREA
!! @param[in]     EI    FLEXURAL RIGIDITY
!! @param[in]     VOGEL VOGEL COEFFICIENT
!! @param[in]     SP    SPACING BETWEEN ROUGHNESS ELEMENTS
!! @param[in]     HVEG  UNDEFLECTED VEGETATION HEIGHT
!! @param[in]     ROEAU WATER DENSITY
!! @param[out]    CP    VEGETATION FRICTION COEFFICIENT
      SUBROUTINE FRICTION_WHITTAKER
     &(VA,HA,CD0,AP0,EI,VOGEL,SP,HVEG,ROEAU,CP)
!
      USE INTERFACE_TELEMAC2D, EX_FRICTION_WHITTAKER =>
     &    FRICTION_WHITTAKER
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN)  :: VA, HA, ROEAU
      DOUBLE PRECISION, INTENT(IN)  :: CD0, AP0, EI, VOGEL, SP, HVEG
      DOUBLE PRECISION, INTENT(OUT) :: CP
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION CA
!
!-----------------------------------------------------------------------
!
!     CA CAUCHY NUMBER
      CA = ROEAU/EI*AP0*MIN(HA/HVEG,1.D0)*HVEG**2*VA**2
      CP = CD0/SP/SP*AP0*MIN(HA/HVEG,1.D0)*CA**(VOGEL/2.D0)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
