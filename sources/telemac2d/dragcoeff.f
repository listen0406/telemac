!> @brief COMPUTES THE DRAG COEFFICIENT BEHIND A CYLINDER.
!!
!! @param[in]     V  VELOCITY UPSTREAM
!! @param[in]     D  DIAMETER
!! @param[in]     VK LAMINAR VISCOSITY
!! @param[out]    CW DRAG COEFFICIENT BEHIND A CYLINDER
      SUBROUTINE DRAGCOEFF
     & (V, D, VK, CW)
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN)  :: V, D, VK
      DOUBLE PRECISION, INTENT(OUT) :: CW
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION              :: RE
!
!=======================================================================!
!=======================================================================!
!
      RE = V * D / VK
!
      IF (RE.LE.800.0D0) THEN
        CW = 3.07D0 / RE**(0.168D0)
      ELSEIF(RE.LE.6000.D0) THEN
        CW = 1.D0
      ELSEIF(RE.LE.11000.0D0) THEN
        CW = 1.0D0+0.2D0*(RE-6000.D0)/5000.D0
      ELSE
        CW = 1.2D0
      ENDIF
!
!=======================================================================!
!=======================================================================!
!
      RETURN
      END
