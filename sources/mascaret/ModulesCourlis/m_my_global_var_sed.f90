Module M_MY_GLOBAL_VAR_SED

  use M_PRECISION

  implicit none

  !-Planimetry parameters
  real(DOUBLE) :: fracH                            ! Pourcentage pour le critere de planimetrage
  real(DOUBLE) :: absolute_clip                    ! clip absolu en cas de desactivation du clipping
  logical      :: clipping_option                  ! planim clipping option
  integer      :: planim_counter = 0               ! planimetry counter
  logical      :: first_planim_required = .true.   !

  !-suspension parameters
  logical      :: suspension_option                ! suspension option
  logical      :: non_cohesive_sed                 ! to compute non-cohesive sed transport
  logical      :: tau_option                       ! shear stress computation option (non-cohesive sed)
  logical      :: implicit_deposit                 ! implicit deposit for suspension
  logical      :: tauE_froude_scheme               ! Froude Scheme for sediment effective stress (from mascaret stress)
  logical      :: suspension_coupled               ! to solve the fully coupled suspension transport equation
  real(DOUBLE) :: C_fluvial = 1.0d0, C_torrential = 1.2d0     ! Coefficient for Adaptive-Froude scheme (default 1/1)
  real(DOUBLE) :: theta = 1.0d0                           ! Implicit part for coupled suspension (default 1.0, fully implicit)

  !-Bedload parameters
  logical      :: sediment_slide_option            ! sediment slide option
  logical      :: without_voids                    ! prise en compte de la porosite
  logical      :: debug_bedload                    ! debug bedload
  logical      :: qstar_option                     ! option for Lefort2014 (Ks over Krwith qstar or not)
  integer      :: bedload_transport_law            ! bedload transport law
  integer      :: bedload_scheme                   ! numerical for bedload transport
  integer      :: fvcell                           ! finite volume control cell definition
  integer      :: recking_morpho                   ! option for type of morphology river (1 for pool-riffle, 2 for others)
  logical      :: recking_q_star_option            ! option to use expression of Tau with Q (True) or with Rh (false)
  real(DOUBLE) :: equilibrium_slope                ! valeur de la pente d'equilibre pour l'option cl amont avec formule
  logical      :: equilibrium_slope_option         ! option cl amont calcule avec la formule de transport et une pente
  real(DOUBLE) :: dm, d16, d84, porosite           ! MS2018 diametre moyen, d16 et d84 pour lefort et recking
  logical      :: bedload_option                   ! bedload option
  logical      :: strickler_slope_option           ! option Strickler pente energie
  logical      :: round_slope_option               ! option arrondi pente energie
  integer      :: round_precision

  real(DOUBLE), dimension(:)  , pointer :: Vsed   => null()      ! Volume de sediments transportes
  real(DOUBLE), dimension(:)  , pointer :: Hsed   => null()      ! Epaisseur de sediments deposes ou erodes
  real(DOUBLE), dimension(:)  , pointer :: myZsl  => null()      ! Cote de la surface libre
  real(DOUBLE), dimension(:)  , pointer :: mySm   => null()      ! Surface mouillee
  real(DOUBLE), dimension(:,:), pointer :: DeltaH => null()

End Module M_MY_GLOBAL_VAR_SED

