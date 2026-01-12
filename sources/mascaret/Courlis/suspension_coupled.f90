module m_suspension_coupled

  implicit none
  contains

subroutine compute_non_cohesive_suspension_coupled ( &
  Cs           , & ! Sand concentration at time T1
  TauE         , & ! Hydraulic effective stress for each section
  Ceq          , & ! Sand equilibrium concentration for each section
  SedLayer     , & ! Parametres sedimentaires des differentes couches
  U            , & ! Cell velocity
  Q            , & ! Interface mass flow
  ws_0         , & ! Wetted surface at time T0
  ws           , & ! Wetted surface at time T1 (t+deltat)
  wp           , & ! Wetted perimeter at time T1 (t+deltat)
  J            , & ! Friction at the interfaces
  DT           , & ! Timestep
  CsInlet      , & ! Sand concentration at the inlet (Dirichlet condition)
  ProfilCourlis, & ! Sedimentary profile
  Params       , & ! Sand transport parameters
  LimiteDepotG , & ! numero du point au dela duquel il peut y a voir depot ou erosion (1er pt immerge)
  LimiteDepotD , & ! numero du dernier pt pour lequel il peut y a voir depot ou erosion (dernier pt immerge)
  source_term  , & ! Contribution source term (kg/s/m)
  Erreur        &
)
  use M_PRECISION           ! Definition de la precision DOUBLE ou SIMPLE
  use M_PARAMETRE_C         ! Constants EPS*, W0, ...
  use M_PROFIL_COURLIS_T    ! PROFIL_COURLIS type definition
  use M_CONSTANTES_TRACER_T ! Transport parameters (convection/diffusion-dispersion)
  use M_COUCHE_T            ! COUCHE_T type definition
  use M_MY_GLOBAL_VAR_SED, only: DeltaH, C_fluvial, C_torrential, theta

  use M_ERREUR_T
  use M_MESSAGE_C           ! Messages d'erreur
  use M_TRAITER_ERREUR_I

  use M_BISSDL_I
  use M_UPWIND_I

  implicit none

  !-Arguments
  real (DOUBLE), dimension(:) , intent(inout) :: Cs
  real(DOUBLE),  dimension(:) , intent(  out) :: TauE
  real(DOUBLE),  dimension(:) , intent(  out) :: Ceq
  type(COUCHE_T),dimension(:) , intent(in   ) :: SedLayer
  real(DOUBLE),  dimension(:) , intent(in   ) :: U, Q, ws_0, ws, wp, J
  real(DOUBLE),                 intent(in   ) :: DT, CsInlet
  integer,       dimension(:) , intent(in   ) :: LimiteDepotG
  integer,       dimension(:) , intent(in   ) :: LimiteDepotD
  real(DOUBLE),  dimension(:) , intent(in   ) :: source_term
  type(PROFIL_COURLIS_T), dimension(:) , intent(inout)  :: ProfilCourlis
  type(CONSTANTES_TRACER_T)   , intent(in   ) :: Params
  type (ERREUR_T),              intent(inout) :: Erreur

  !-Internal variables
  integer :: nSect, i, k, id_sed
  real(DOUBLE) :: rho, rhos, Qv, Rh, Rh13, F2, V2, W52, DTDX
  real(DOUBLE) :: delta_X(size(ProfilCourlis)), H_evolution(size(ProfilCourlis))

  real(DOUBLE), dimension(:), allocatable :: A, B, C, D         ! matrix coefficients
  real(DOUBLE), dimension(:), allocatable :: Cdisp(:) ! dispersion coefficient
  real(DOUBLE) :: QLP, QLM, QRP, QRM, D1, D2, D3, downwind_weight, centered_weight

  !-Constant initialisation
  Rho  = 1000._DOUBLE
  RhoS = 2600._DOUBLE
  W52  = 2.5_DOUBLE
  id_sed = 2

  nSect = size(ws)

  !-Compute wetted delta_X
  do i = 1, nSect
    delta_X(i) = ProfilCourlis(i)%X(LimiteDepotD(i)) -  ProfilCourlis(i)%X(LimiteDepotG(i))
  end do

  !---Compute equilibrium concentration Ceq
  do i = 2, nSect-1
    ! Hydraulic radius of the section
    Rh = max(ws(i)/wp(i), EPS8)
    ! Effectif friction stress for non-cohesive sediment
    V2 =  U(i)* U(i) ! Velocity squared
    ! Froude squared
    F2 = V2 / (Gpes * Rh)

    ! Off-centering scheme based on Froude number using interface stresses from hydraulic solver
    if  (F2 > C_torrential) then ! super-critical, off-center righ
      downwind_weight = 1.0D0
    else if (F2 < C_fluvial) then
      downwind_weight = 0.0D0
    else
      downwind_weight = (F2 - C_fluvial) / (C_torrential - C_fluvial)
    end if
    centered_weight = 1 - downwind_weight

    Rh = downwind_weight * max((ws(i)/wp(i) + ws(i+1)/wp(i+1) )/W2, EPS8) &
        + centered_weight * max( (ws(i)/wp(i) + ws(i-1)/wp(i-1) )/W2, EPS8)
    Rh13 = Rh**(1._DOUBLE/3._DOUBLE)
    TauE(i) = Rho * Gpes * Rh * ( downwind_weight * (J(i) + J(i+1) )/W2 + centered_weight * (J(i-1) + J(i))/W2 )

    ! Sediment discharge (Engelund-Hansen)
    if (SedLayer(id_sed)%D50 > 0.0 .and. TauE(i) > EPS8) then
      Qv  = 0.05_DOUBLE * sqrt(SedLayer(id_sed)%D50 / Gpes / 1.6_DOUBLE) * &
          SedLayer(id_sed)%Kt * SedLayer(id_sed)%Kt * Rh13 / (Rho*Gpes) * &
          (TauE(i)**W52) / (((RhoS-Rho) * Gpes * SedLayer(id_sed)%D50)**W32)
    else
      Qv  = 0.0
    end if
    ! Equilibrium concentration
    if (ABS(ws(i)*U(i)) < EPS8) then
      Ceq(i) = 0.0
    else
      Ceq(i) = (ProfilCourlis(i)%X(LimiteDepotD(i)) -  ProfilCourlis(i)%X(LimiteDepotG(i))) *&
          RhoS * Qv / (ws(i)*U(i))
    end if
  end do

  !---Mise à jour des coefficients de dispersion
  allocate(Cdisp(nSect))
  call compute_dispersion_coeff(Cdisp, Params, U, nSect)

  !---Constructing linear system
  allocate(A(nSect))
  Allocate(B(nSect))
  allocate(C(nSect))
  allocate(D(nSect))

  !---X0 Dirichlet BC
  A(1) = W0
  B(1) = W1
  C(1) = W0
  D(1) = CsInlet
  !---XN Neumann BC
  A(nSect) = -W1
  B(nSect) =  W1
  C(nSect) =  W0
  D(nSect) =  W0

  ! Computing explicit part sand deposit/erosion
  do i = 2, size(Cs)-1
    H_evolution(i) = (1.0D0 - theta) * (Cs(i) - Ceq(i)) *  DT * SedLayer(2)%Wc / (SedLayer(2)%Cfond)
  end do

  !---Constructing linear system
  do i = 2 , nSect - 1
    ! DT/DX
    DTDX = DT / ProfilCourlis(i)%delta
    ! Q_i-1/2 upwind scheme
    QLP = max(W0, Q(i-1))
    QLM = Q(i-1) - QLP
    ! Q_i+1/2 upwind scheme
    QRP = max(W0, Q(i))
    QRM = Q(i) - QRP

    ! Diffusion/Dispersion
    D1 = W2 /((ProfilCourlis(i)%delta * (ProfilCourlis(i)%delta + ProfilCourlis(i-1)%delta)))
    D3 = W2 /((ProfilCourlis(i)%delta * (ProfilCourlis(i)%delta + ProfilCourlis(i+1)%delta)))
    D2 = D1 + D3

    ! (A,B,C)_i^n+1
    A(i) =  - theta * DTDX * QLP - D1 * ws(i) * Cdisp(i)
    B(i) =  ws(i) + theta * DTDX * ( QRP - QLM ) + theta * DT * SedLayer(id_sed)%Wc * delta_X(i) + D2 * ws(i) * Cdisp(i)
    C(i) = theta * DTDX * QRM - D3 * ws(i) * Cdisp(i)
    D(i) =  ws_0(i) * Cs(i) + (Ceq(i) - (1.0D0 - theta) * Cs(i)) *  DT * SedLayer(id_sed)%Wc * delta_X(i) &
        + (1.0D0-theta) * DTDX * (QLP * Cs(i-1) - ( QRP - QLM ) * Cs(i) - QRM * Cs(i+1)) + source_term(i)
  end do

  ! Solving linear system
  call Bissdl  (  &
    Cs     ,  & ! Solution C_n+1
    A      ,  & ! ! Coefficient
    B      ,  & ! ! de la
    C      ,  & ! ! matrice de
    D      ,  & ! ! diffusion
    nSect ,  & ! Nombre de point des tableaux
    Erreur   )

  ! Computing sand deposit/erosion
  do i = 2, size(Cs)-1

    H_evolution(i) =  H_evolution(i) + theta * (Cs(i) - Ceq(i)) *  DT * SedLayer(2)%Wc / (SedLayer(2)%Cfond)
    do k = LimiteDepotG(i), LimiteDepotD(i)
      ProfilCourlis(i)%Z(1,k) = ProfilCourlis(i)%Z(1,k) + H_evolution(i)
      DeltaH(k,i) = DeltaH(k,i) + H_evolution(i)

    end do
  end do

  deallocate(A, B, C, D)

end subroutine compute_non_cohesive_suspension_coupled

end module m_suspension_coupled