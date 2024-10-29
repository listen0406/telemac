subroutine compute_dispersion_coeff(Cdisp, ConsConv, Vit, Nbsect)
  ! Cette fonction calcule les valeurs de coefficient de dipersion pour le
  ! transport de sables ou de vases. La loi est :
  ! Dispersion = Coeff1 + Coeff2 x U
  use M_PRECISION ! Definition de la precision DOUBLE ou SIMPLE
  use M_CONSTANTES_TRACER_T ! Paramètres pour le transport (Convection/Diffusion)
  implicit none
  !---Arguments
  real(DOUBLE), dimension(Nbsect), intent(inout) :: Cdisp
  type(CONSTANTES_TRACER_T),       intent(in   ) :: ConsConv
  real(DOUBLE), dimension(Nbsect), intent(in   ) :: Vit
  integer,                         intent(in   ) :: Nbsect
  !---Variables locales
  integer :: i

  do i=1,Nbsect
    Cdisp(i) = ConsConv%CoefDiffu(1) * Vit(i) + ConsConv%CoefDiffu(2)
  end do

end subroutine compute_dispersion_coeff