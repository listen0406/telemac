!> @brief COMPUTES FRICTION COEFFICIENT FOR SUBMERGED AND NON-SUBMERGED
!!        VEGETATION USING A HYBRID MODEL BETWEEN BAPTIST (2007) APPROACH
!!        FOR FREE LAYER AND JAERVELA (2004) APPROACH FOR VEGETATION LAYER
!!
!! @param[in]     VA     VELOCITY
!! @param[in]     HA     WATER DEPTH
!! @param[in]     CDX    SPECIES SPECIFIC DRAG COEFFICIENT
!! @param[in]     LAI    LAI VEGETATION PARAMETER
!! @param[in]     UREF   REFERENCE VELOCITY
!! @param[in]     VOGEL  VOGEL COEFFICIENT FOR FLEXIBILITY
!! @param[in]     HVEG   HEIGHT OF VEGETATION
!! @param[in]     KARMAN VON KARMAN CONSTANT
!! @param[out]    CP     VEGETATION FRICTION COEFFICIENT
      SUBROUTINE FRICTION_HYBRID
     &(VA,HA,CDX,LAI,UREF,VOGEL,HVEG,KARMAN,CP)
!
      USE INTERFACE_TELEMAC2D, EX_FRICTION_HYBRID => FRICTION_HYBRID
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN)  :: CDX, LAI, UREF, VOGEL, HVEG
      DOUBLE PRECISION, INTENT(OUT) :: CP
      DOUBLE PRECISION, INTENT(IN)  :: VA, HA, KARMAN
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION TERM1, TERM2
!
!-----------------------------------------------------------------------
!
      TERM1 = 1.D0/
     &  SQRT(CDX * LAI * (MAX(VA/UREF,1.D0))**VOGEL * MIN(HA/HVEG,1.D0))
      TERM2 = LOG(MAX(HA/HVEG,1.D0))/KARMAN/SQRT(2.D0)
      CP = 1.D0/(TERM1+TERM2)**2
!
!-----------------------------------------------------------------------
!
      RETURN
      END
