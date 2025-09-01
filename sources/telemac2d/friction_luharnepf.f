!> @brief COMPUTES FRICTION COEFFICIENT FOR VEGETATION
!!        WITH LUHAR AND NEPF(2013) APPROACH
!!
!! @param[in]     HA   WATER DEPTH
!! @param[in]     CD   BULK DRAG COEFFICIENT FOR VEGETATION
!! @param[in]     CV   FRICTION COEFFICIENT ON TOP OF VEGETATION LAYER
!! @param[in]     A    FRONTAL AREA PER VOLUME
!! @param[in]     HVEG HEIGHT OF VEGETATION
!! @param[out]    CP   VEGETATION FRICTION COEFFICIENT
      SUBROUTINE FRICTION_LUHARNEPF
     &(HA,CD,CV,A,HVEG,CP)
!
      USE INTERFACE_TELEMAC2D, EX_FRICTION_LUHARNEPF =>
     &    FRICTION_LUHARNEPF
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN)  :: HA,CD,CV,A,HVEG
      DOUBLE PRECISION, INTENT(OUT) :: CP
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION TERM1, TERM2
!
!-----------------------------------------------------------------------
!
      TERM1 = SQRT(1.D0/CV)*SQRT((1.D0-MIN(HVEG/HA,1.D0))**3)
      TERM2 = MIN(HVEG/HA,1.D0)/SQRT(CD*A*MIN(HA,HVEG))
      CP = 1.D0/(TERM1+TERM2)**2
!
!-----------------------------------------------------------------------
!
      RETURN
      END
