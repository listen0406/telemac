Module M_MY_GLOBAL_VAR_SED

  use M_PRECISION

  implicit none

  integer      :: NIteSed = 0                      ! Nombre d'iterations de calcul sedimentaire
!  real(DOUBLE) :: fracH = 0.05D0                   ! MS2018 ==> devient un mot-cle
  real(DOUBLE) :: fracH                            ! Pourcentage pour le critere de planimetrage
  real(DOUBLE) :: absolute_clip                    ! clip absolu en cas de desactivation du clipping
  logical      :: optionPente                      ! MS2018 choix entre une pente locales ou non
  real(DOUBLE) :: porosite           ! MS2018 diametre moyen, d16 et d84 pour lefort et recking
  logical      :: bedload_option                   ! bedload option
  logical      :: suspension_option                ! bedload option
  logical      :: tau_option                       ! shear stress computation option
  logical      :: sediment_slide_option            ! sediment slide option
  logical      :: clipping_option                  ! planim clipping option
  logical      :: without_voids                    ! prise en compte de la porosite
  logical      :: debug_bedload                    ! debug bedload
  logical      :: qstar_option                     ! option for Lefort2014 (Ks over Krwith qstar or not)
  integer      :: bedload_transport_law            ! bedload transport law

  integer      :: recking_morpho                   ! option for type of morphology river (1 for pool-riffle, 2 for others)
  logical      :: recking_q_star_option            ! option to use expression of Tau with Q (True) or with Rh (false)

  real(DOUBLE) :: equilibrium_slope                ! valeur de la pente d'equilibre pour l'option cl amont avec formule
  logical      :: equilibrium_slope_option         ! option cl amont calcule avec la formule de transport et une pente

  logical      :: strickler_slope_option           ! option Strickler pente energie
  logical      :: round_slope_option               ! option arrondi pente energie
  integer      :: round_precision
  logical      :: granulometry_option              ! option for define variable granulometry
  logical      :: morphological_width_option       ! option for define variable morphological width (only for bedload with lefort)
  character(255) :: granulo_var_filename           ! Name of the granulometry filename containing grain size for each profile
  real(DOUBLE), dimension(:)  , pointer :: LONG_D50_SIZES => null() ! Table containing d50 grain size on each profile (granulometry_option)
  real(DOUBLE), dimension(:)  , pointer :: LONG_DM_SIZES => null() ! Table containing dm grain size on each profile (granulometry_option)
  real(DOUBLE), dimension(:)  , pointer :: LONG_D16_SIZES => null() ! Table containing d16 grain size on each profile (granulometry_option)
  real(DOUBLE), dimension(:)  , pointer :: LONG_D84_SIZES => null() ! Table containing d84 grain size on each profile (granulometry_option)
  real(DOUBLE), dimension(:)  , pointer :: MORPHO_INV_WIDTHS => null() ! Table containing morphological widths on each profile

  integer      :: NbD                              ! Nombre de dragage considere
  logical     , allocatable :: YNDrg(:)            ! Le dragage a ete realise ou non
  real(DOUBLE), allocatable :: TDrg(:),DebDrg(:),FinDrg(:),ProfDrg(:) ! Parametres de dragage

  integer      :: NbD                              ! Nombre de dragage considere
  logical     , allocatable :: YNDrg(:)            ! Le dragage a ete realise ou non
  real(DOUBLE), allocatable :: TDrg(:),DebDrg(:),FinDrg(:),ProfDrg(:) ! Parametres de dragage

  real(DOUBLE), dimension(:)  , pointer :: Vsed   => null()      ! Volume de sediments transportes
  real(DOUBLE), dimension(:)  , pointer :: Hsed   => null()      ! Epaisseur de sediments deposes ou erodes
  real(DOUBLE), dimension(:)  , pointer :: myZsl  => null()      ! Cote de la surface libre
  real(DOUBLE), dimension(:)  , pointer :: mySm   => null()      ! Surface mouillee
  real(DOUBLE), dimension(:,:), pointer :: DeltaH => null()

CONTAINS
  FUNCTION STRING_ARGUMENT_COUNT(STR) RESULT(N_ARGS)
    CHARACTER(LEN=*), INTENT(IN) :: STR
    CHARACTER(LEN=1) :: CH
    INTEGER :: N, N_ARGS
    LOGICAL :: IS_NEW_ARG
    ! The character which is used to separate the arguments in STR
    CHARACTER(LEN=1), PARAMETER :: CH_SPACE = ' ', CH_TAB = ACHAR(9)
    N_ARGS = 0; IS_NEW_ARG = .TRUE. ! init
    DO N = 1, LEN_TRIM(STR)
       CH = STR(N:N) ! current character
       IF(CH == CH_SPACE .OR. CH == CH_TAB) THEN
          IS_NEW_ARG = .TRUE.
       ELSEIF(IS_NEW_ARG) THEN
          N_ARGS = N_ARGS + 1
          IS_NEW_ARG = .FALSE.
       END IF
    END DO
  END FUNCTION STRING_ARGUMENT_COUNT

End Module M_MY_GLOBAL_VAR_SED

