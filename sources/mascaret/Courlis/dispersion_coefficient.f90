subroutine compute_dispersion_coeff(Cdisp, ConsConv, Vit, Nbsect)
  ! Cette fonction calcule les valeurs de coefficient de dipersion pour le
  ! transport de sables ou de vases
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

  if (ConsConv%Diff) then
    select case (ConsConv%OptionCalculDisp)
      !- Valeur de dispersion fixe en m2/s
    case(1)
      do i=1,Nbsect
        Cdisp(i) = ConsConv%CoefDiffu(1)
      end do
      !- Coefficient du dispersion linéaire en vitesse en m (avec offset en m2/s)
    case(2)
      do i=1,Nbsect
        Cdisp(i) = ConsConv%CoefDiffu(1) * Vit(i) + ConsConv%CoefDiffu(2)
      end do
    end select
  else
    Cdisp(:) = 0.0D0
  end if

end subroutine compute_dispersion_coeff