!> @brief COMPUTES FRICTION COEFFICIENT FOR SUBMERGED AND NON-SUBMERGED
!!        VEGETATION FROM PARAMETERS WITH VASTILA(2014) APPROACH
!!
!! @param[in]     VA     VELOCITY
!! @param[in]     HA     WATER DEPTH
!! @param[in]     CDXF   SPECIES SPECIFIC DRAG COEFFICIENT FOR FOLIAGE
!! @param[in]     LAI    LEAF AREA INDEX
!! @param[in]     UREFF  FOLIAGE REFERENCE VELOCITY
!! @param[in]     VOGELF FOLIAGE VOGEL COEFFICIENT
!! @param[in]     CDXS   SPECIES SPECIFIC DRAG COEFFICIENT FOR STEM
!! @param[in]     SAI    STEM AREA INDEX
!! @param[in]     UREFS  STEM REFERENCE VELOCITY
!! @param[in]     VOGELS STEM VOGEL COEFFICIENT
!! @param[in]     HVEG   HEIGHT OF VEGETATION
!! @param[out]    CP     VEGETATION FRICTION COEFFICIENT
      SUBROUTINE FRICTION_VASTILA
     &(VA,HA,CDXF,LAI,UREFF,VOGELF,CDXS,SAI,UREFS,VOGELS,HVEG,CP)
!
      USE INTERFACE_TELEMAC2D, EX FRICTION_VASTILA => FRICTION_VASTILA
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN) :: VA, HA, HVEG
      DOUBLE PRECISION, INTENT(IN) :: CDXF, LAI, UREFF, VOGELF
      DOUBLE PRECISION, INTENT(IN) :: CDXS, SAI, UREFS, VOGELS
      DOUBLE PRECISION, INTENT(OUT) :: CP
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION CPF, CPS
!
!-----------------------------------------------------------------------
!
      CPF = CDXF*LAI*(MAX(VA/UREFF,1.D0))**VOGELF*MIN(HA/HVEG,1.D0)
      CPS = CDXS*SAI*(MAX(VA/UREFS,1.D0))**VOGELS*MIN(HA/HVEG,1.D0)
      CP  = CPS + CPF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
