!> @brief COMPUTES FRICTION COEFFICIENT FOR SUBMERGED AND NON-SUBMERGED
!!        VEGETATION FROM PARAMETERS WITH JAERVELAE APPROACH
!!
!! @param[in]     VA    VELOCITY
!! @param[in]     HA    WATER DEPTH
!! @param[in]     CDX   SPECIES SPECIFIC DRAG COEFFICIENT
!! @param[in]     LAI   LAI VEGETATION PARAMETER
!! @param[in]     UREF  REFERENCE VELOCITY
!! @param[in]     VOGEL VOGEL COEFFICIENT FOR FLEXIBILITY
!! @param[in]     HVEG  HEIGHT OF VEGETATION
!! @param[out]    CP    VEGETATION FRICTION COEFFICIENT
      SUBROUTINE FRICTION_JAERVELAE
     &(VA,HA,CDX,LAI,UREF,VOGEL,HVEG,CP)
!
      USE INTERFACE_TELEMAC2D, EX_FRICTION_JAERVELAE =>
     &    FRICTION_JAERVELAE
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN)  :: VA, HA
      DOUBLE PRECISION, INTENT(IN)  :: CDX, LAI, UREF, VOGEL, HVEG
      DOUBLE PRECISION, INTENT(OUT) :: CP
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CP = CDX * LAI * (MAX(VA/UREF,1.D0))**VOGEL * MIN(HA/HVEG,1.D0)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
