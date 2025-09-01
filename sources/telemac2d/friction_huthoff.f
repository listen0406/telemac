!> @brief COMPUTES FRICTION COEFFICIENT FOR SUBMERGED AND NON-SUBMERGED
!!        VEGETATION FROM PARAMETERS WITH HUTHOFF ET AL. (2007) APPROACH
!!
!! @param[in]     HA   WATER DEPTH
!! @param[in]     CD   BULK DRAG COEFFICIENT FOR VEGETATION
!! @param[in]     MD   VEGETATION DENSITY * VEGETATION DIAMETER
!! @param[in]     HVEG HEIGHT OF VEGETATION
!! @param[in]     SP   SPACING BETWEEN VEGETATION
!! @param[out]    CP   VEGETATION FRICTION COEFFICIENT
      SUBROUTINE FRICTION_HUTHOFF
     &(HA,CD,MD,HVEG,SP,CP)
!
      USE INTERFACE_TELEMAC2D, EX_FRICTION_HUTHOFF => FRICTION_HUTHOFF
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN)  :: HA, CD, MD, HVEG, SP
      DOUBLE PRECISION, INTENT(OUT) :: CP
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION P, UR, HM, Z
!
!-----------------------------------------------------------------------
!
      Z  = MIN(HVEG/HA,1.D0)
      P  = 2.D0/3.D0*(1.D0-Z**5)
      HM = SQRT(Z) + (1.D0-Z)*((HA-HVEG)/SP)**P
      UR = CD*MD*MIN(HVEG,HA)
      CP = UR/HM/HM
!
!-----------------------------------------------------------------------
!
      RETURN
      END
