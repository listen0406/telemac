Subroutine Courlis      (  &

  CVase           ,  & ! Concentration des vases en suspension
  CSable          ,  & ! Concentration des sables en suspension
  QVaseCouche     ,  & ! Flux de depot des vases par couche (> 0 depot, < 0 erosion)
  QSableCouche    ,  & ! Flux de depot des sables par couche (> 0 depot, < 0 erosion)
  QVase           ,  & ! Flux de depot des vases (> 0 depot, < 0 erosion)
  QSable          ,  & ! Flux de depot des sables (> 0 depot, < 0 erosion)
  QApportVase     ,  & ! Flux de d'apport lineaires des vases
  QApportSable    ,  & ! Flux de d'apport lineaires des sables
  TauH            ,  & ! Contrainte hydraulique locale (depend du tirant d'eau local)
  TauHMoy         ,  & ! Contrainte hydraulique moyenne dans la section
  TauHMax         ,  & ! Contrainte hydraulique maximale dans la section
  TauE            ,  & ! Contrainte hydraulique effective (depend du rayon hydr.)
  TauEMoy         ,  & ! Contrainte hydraulique effective moyenne ds section
  TauEMax         ,  & ! Contrainte hydraulique effective maximale ds section
  Ceq             ,  & ! Concentration d'equilibre des sables locale
  CeqMoy          ,  & ! Concentration d'equilibre des sables moyenne dans la section
  ProfilCourlis   ,  & ! Profils sedimentaires
  CL_Vase         ,  & ! CL amont de la concentration en Vase
  CL_Sable        ,  & ! CL amont de la concentration en Sable
  ApportVase      ,  & ! Apports en vase
  ApportSable     ,  & ! Apports en sable
  Apport          ,  & ! Apports hydrauliques
  LoiHydrau       ,  & ! Lois hydrauliques
  LoiConc         ,  & ! Lois de concentration
  TempsCourlis    ,  & ! Temps du calcul
  TempsInitial    ,  & ! Premier temps
  DtCourlis       ,  & ! Pas de temps
  Sm0             ,  & ! Surface mouillee a t
  Sm1             ,  & ! Surface mouillee a t+DtCourlis
  Vit1            ,  & ! Vitesse moyenne par section a t+DtCourlis
  ! ML: passage torrentiel
  DebitFlux       ,  & ! Flux de masse aux interface calculé par Mascaret
  FrottFlux       ,  &
  !
  Zsurf1          ,  & ! Cote de la surface libre a t+DtCourlis
  Pm1             ,  & ! Perimetre mouille a t+DtCourlis
  ConsConv        ,  & ! Parametres schema de convection
  CoucheSed       ,  & ! Parametres sedimentaires des differentes couches
  LimiteSable     ,  & ! % de sable a partir duquel la couche est traitee suivant les lois du sable
  Talus           ,  & ! Parametres relatifs aux talus
  Resini          ,  & ! Resistance initiale des blocs au mouvement
  SurPl           ,  & !
  FluxVase        ,  & ! Bilan sur les flux de vases
  FluxSable       ,  & ! Bilan sur les flux de sables
  MasseVase       ,  & ! Bilan sur les masses de vases
  MasseSable      ,  & ! Bilan sur les masses de sables
  DepotCumulCouche,  & ! Depot cumule /profil et /couche (> 0 depot, < 0 erosion)
  VolSedDepot     ,  & ! Volume de sedimt depose depuis debut du calcul
  DeltaSurfaceSed ,  & ! Variation de la surface sedimentaire
  phase_talus     ,  & ! calcul de la stabilite des berges
  Erreur          )

!*************************************************************************
!  PROGICIEL : COURLIS           Ch. BERTIER - M. Jodeau
!
!  VERSION : 5.1       08-2009  Copyright EDF-CETMEF
!
!*************************************************************************
!=========================================================================
!
!  Fonction : Calcule les termes sources  et resout l'equation de
!  --------    transport (convection - diffusion) des sediments dans l'eau
!
!  Sous-programme appelant : Superviseur
!  -----------------------
!
!  Sous-programme appele : StabiliteTalus
!  ---------------------   LimiteDepot
!                          DansLo
!                          Bilan
!
!=========================================================================

use M_PRECISION                 ! Definition de la precision DOUBLE ou SIMPLE
use M_PARAMETRE_C               ! Definition des constante tq EPS*, W0, ...
use M_CONSTANTES_CALCUL_C       ! Constantes num, phys et info

use M_PROFIL_COURLIS_T          ! Definition du type PROFIL_COURLIS
use M_COUCHE_T                  ! Definition du type COUCHE_T
use M_APPORT_T                  ! Definition du type APPORT_T
use M_SOURCE_TRACER_T           ! Donnees des sources d'un traceur
use M_CONSTANTES_TRACER_T       ! parametres schema de convection
use M_CL_COURLIS_T              ! Definition du type CL_COURLIS_T
use M_LOI_T                     ! Definition du type LOI_T
use M_LOI_CONC_T                ! Definition du type LOI_T
use M_TALUS_T                   ! Definition du type TALUS_T
use M_BILAN_FLUX_T              ! Definition du type BILAN_FLUX_T
use M_BILAN_MASSE_T             ! Definition du type BILAN_MASS_T

use M_ERREUR_T                  ! Type ERREUR_T
use M_MESSAGE_C                 ! Messages d'erreur
use M_TRAITER_ERREUR_I          ! Traitement de l'errreur

use M_StabiliteTalus_I
use M_LimiteDepot_I
use M_compute_bedload_I
use M_compute_suspension_I
use m_suspension_coupled
use M_Bilan_Courlis_I
use M_CalcApport_I

use M_MY_GLOBAL_VAR_SED

!=========================================================================
! DECLARATIONS
!=========================================================================

!.. Implicit Declarations ..
  implicit none

! Variables d'entree
  real(DOUBLE)                             :: DtCourlis, TempsCourlis, TempsInitial
  type(CONSTANTES_TRACER_T), intent(inout) :: ConsConv(2)

  integer                               , intent(in)     :: phase_talus

  real(DOUBLE)          , dimension(:)  , intent(in   )  :: Zsurf1
  real(DOUBLE)          , dimension(:)  , intent(in   )  :: Sm0, Sm1, Pm1
  real(DOUBLE)                          , intent(in   )  :: LimiteSable
  type(COUCHE_T)        , dimension(:)  , intent(in   )  :: CoucheSed
  type(LOI_T)           , dimension(:)  , intent(in   )  :: LoiHydrau
  type(LOI_CONC_T)      , dimension(:)  , intent(in   )  :: LoiConc
  type(TALUS_T)                         , intent(in   )  :: Talus
  real(DOUBLE)          , dimension(:,:), intent(in   )  :: Resini

! Variables de sortie
  type(PROFIL_COURLIS_T), dimension(:)  , intent(inout)  :: ProfilCourlis
  type(CL_COURLIS_T)                    , intent(inout)  :: CL_Vase, CL_Sable
  type(SOURCE_TRACER_T) , dimension(:)  , intent(inout)  :: ApportVase
  type(SOURCE_TRACER_T) , dimension(:)  , intent(inout)  :: ApportSable
  type(APPORT_T)        , dimension(:)  , intent(inout)  :: Apport
  real(DOUBLE)          , dimension(:)  , intent(inout)  :: CVase, CSable
  real(DOUBLE)          , dimension(:,:), intent(inout)  :: QVaseCouche
  real(DOUBLE)          , dimension(:,:), intent(inout)  :: QSableCouche
  real(DOUBLE)          , dimension(:)  , intent(  out)  :: QVase, QSable
  real(DOUBLE)          , dimension(:)  , intent(  out)  :: QApportVase
  real(DOUBLE)          , dimension(:)  , intent(  out)  :: QApportSable
  real(DOUBLE)          , dimension(:,:), intent(  out)  :: TauH, TauE, Ceq
  real(DOUBLE)          , dimension(:)  , intent(  out)  :: TauHMoy, TauHMax
  real(DOUBLE)          , dimension(:)  , intent(  out)  :: TauEMoy, TauEMax
  real(DOUBLE)          , dimension(:)  , intent(  out)  :: CeqMoy
  real(DOUBLE)          , dimension(:)  , intent(inout)  :: Vit1
  real(DOUBLE)          , dimension(:)  , intent(in   )  :: DebitFlux
  real(DOUBLE)          , dimension(:)  , intent(in   )  :: FrottFlux


  integer               , dimension(:,:), intent(inout)  :: SurPl

  type(BILAN_FLUX_T)                    , intent(  out)  :: FluxVase, FluxSable
  type(BILAN_MASSE_T)                   , intent(inout)  :: MasseVase, MasseSable
  real(DOUBLE)          , dimension(:)  , intent(inout)  :: DeltaSurfaceSed
  real(DOUBLE)          , dimension(:,:), intent(inout)  :: DepotCumulCouche
  real(DOUBLE)                          , intent(inout)  :: VolSedDepot

! Variables locales
  integer                                               :: i,k      ! Compteurs  ! PU2017 : Mise en commentaire
  integer                                               :: NbProfil  ! Nombre de profils

  integer               , dimension(:)  , pointer        :: LimiteDepotG, LimiteDepotD
  real(DOUBLE)          , dimension(size(ProfilCourlis)) :: AbsProfCourlis

! Traitement des erreurs
  type(ERREUR_T), intent(inout)                          :: Erreur
  integer                                                :: retour  ! Code de retour de la fonction read, allocate
!  character(132) :: arbredappel_old                              ! Ancien arbre d'appel  ! PU2017 : Mise en commentaire

!=========================================================================

  Erreur%Numero      = 0
!  arbredappel_old    = trim(Erreur%arbredappel)  ! PU2017 : Mise en commentaire
  Erreur%arbredappel = trim(Erreur%arbredappel)//'=>Courlis'

  If (DtCourlis == 0.0) Then
    return
  Endif

!=========================================================================
! Initialisation et allocation des tableaux locaux
!=========================================================================

  NbProfil = size(ProfilCourlis)

  Allocate(LimiteDepotG(NbProfil),STAT=retour)
  If (retour /= 0) then
    Erreur%Numero = 5
    Erreur%ft   = err_5
    Erreur%ft_c = err_5c
    call TRAITER_ERREUR (Erreur, 'LimiteDepotG')
    return
  End if

  Allocate(LimiteDepotD(NbProfil),STAT=retour)
  If (retour /= 0) then
    Erreur%Numero = 5
    Erreur%ft   = err_5
    Erreur%ft_c = err_5c
    call TRAITER_ERREUR (Erreur, 'LimiteDepotD')
    return
  End if

!=========================================================================
! Calcul de la stabilite des berges
!=========================================================================
  If (phase_talus == PHASE_CALCUL .AND. sediment_slide_option) Then

    call StabiliteTalus  (  &
      ProfilCourlis  ,  & ! Profils sedimentaires
      Talus          ,  & ! Parametres relatifs aux talus
      DtCourlis      ,  & ! Pas de temps
      Zsurf1         ,  & ! Cote de la surface libre
      CoucheSed      ,  & ! Parametres sedimentaires des differentes couches
      Resini         ,  & ! Resistance initiale des blocs au mouvement
      SurPl          ,  & !
      Erreur         )

    If (Erreur%Numero /= 0) Then
      return
    Endif

  Endif

!=========================================================================
! Calcul des points limites de la partie immergee
!=========================================================================
  call LimiteDepot         (  &
    LimiteDepotG       ,  & ! numero du point au dela duquel il peut y a voir depot ou erosion (1er pt immerge)
    LimiteDepotD       ,  & ! numero du dernier pt pour lequel il peut y a voir depot ou erosion (dernier pt immerge)
    Zsurf1             ,  & ! Cote de la surface libre
    ProfilCourlis      ,  & ! Profils sedimentaires
    NbProfil           ,  & ! Nombre de profils
    Erreur             )

  If (Erreur%Numero /= 0) Then
    return
  Endif

!=========================================================================
! Calcul des termes sources par apport, depot-erosion et de l'equation
!  de transport diffusion
!=========================================================================
  if(bedload_option) then
    call compute_bedload  (  &
      CVase           ,  & ! Concentration des vases en suspension
      CSable          ,  & ! Concentration des sables en suspension
      QVaseCouche     ,  & ! Flux de depot des vases par couche (> 0 depot, < 0 erosion)
      QSableCouche    ,  & ! Flux de depot des sables par couche (> 0 depot, < 0 erosion)
      QVase           ,  & ! Flux de depot des vases (> 0 depot, < 0 erosion)
      QSable          ,  & ! Flux de depot des sables (> 0 depot, < 0 erosion)
      QApportVase     ,  & ! Flux de d'apport lineaires des vases
      QApportSable    ,  & ! Flux de d'apport lineaires des sables
      TauH            ,  & ! Contrainte hydraulique locale (depend du tirant d'eau local)
      TauHMoy         ,  & ! Contrainte hydraulique moyenne dans la section
      TauHMax         ,  & ! Contrainte hydraulique maximale dans la section
      TauE            ,  & ! Contrainte hydraulique effective (depend du rayon hydr.)
      TauEMoy         ,  & ! Contrainte hydraulique effective moyenne ds section
      TauEMax         ,  & ! Contrainte hydraulique effective maximale ds section
      Ceq             ,  & ! Concentration d'equilibre des sables locale
      CeqMoy          ,  & ! Concentration d'equilibre des sables moyenne dans la section
      ProfilCourlis   ,  & ! Profils sedimentaires
      CL_Vase         ,  & ! CL amont de la concentration en Vase
      CL_Sable        ,  & ! CL amont de la concentration en Sable
      ApportVase      ,  & ! Apports en vase
      ApportSable     ,  & ! Apports en sable
      Apport          ,  & ! Apports hydrauliques
      LoiHydrau       ,  & ! Lois hydrauliques
      LoiConc         ,  & ! Lois de concentration
      TempsCourlis    ,  & ! Temps du calcul
      TempsInitial    ,  & ! Premier temps
      DtCourlis       ,  & ! Pas de temps
      Zsurf1          ,  & ! Cote de la surface libre
      Sm0             ,  & ! Surface mouillee a t
      Sm1             ,  & ! Surface mouillee a t+dt
      Vit1            ,  & ! Vitesse moyenne par section a t+dt
      Pm1             ,  & ! Perimetre mouille a t+dt
      CoucheSed       ,  & ! Parametres sedimentaires des differentes couches
      LimiteDepotG    ,  & ! numero du point au dela duquel il peut y a voir depot ou erosion (1er pt immerge)
      LimiteDepotD    ,  & ! numero du dernier pt pour lequel il peut y a voir depot ou erosion (dernier pt immerge)
      LimiteSable     ,  & ! % de sable a partir duquel la couche est traitee suivant les lois du sable
      Erreur          )

    If (Erreur%Numero /= 0) Then
      return
    Endif
  endif

  if(suspension_option) then
    ! Computing contribution source terms for (non-)cohesive sediments
    do i = 1, NbProfil
      QVase(i)  = W0
      QSable(i) = W0
      do k = 1, size(CoucheSed)
        QVaseCouche(k,i)  = W0
        QSableCouche(k,i) = W0
      end do
      if (size(apport) /= 0) then
        QApportVase(i)  = W0
        QApportSable(i) = W0
      end if
    end do

    call CalcApport   (    &
        CL_Vase           ,  & ! CL amont de la concentration en Vase
        CL_Sable          ,  & ! CL amont de la concentration en Sable
        QApportVase       ,  & ! Debit de l'apport en vase en (kg/s/m)
        QApportSable      ,  & ! Debit de l'apport en sable en (kg/s/m)
        ApportVase        ,  & ! Apports en vase
        ApportSable       ,  & ! Apports en sable
        Apport            ,  & ! Apports hydrauliques
        LoiHydrau         ,  & ! Lois hydrauliques
        LoiConc           ,  & ! Lois de concentration
        TempsCourlis      ,  & ! Temps
        ProfilCourlis%Abs ,  & ! Abscisse des sections de calcul (ProfilCourlis%Abs)
        Erreur            )    ! Erreur

    If (Erreur%Numero /= 0) Then
      return
    Endif

    if (suspension_coupled) then
      ! Solving implicitly the full transport equation (advection+deposit/erosion+diffusion)
      call compute_non_cohesive_suspension_coupled( &
        CSable       , & ! sand concentration at time T1
        TauEMoy      , & ! Contrainte hydraulique effective moyenne dans la section
        CeqMoy       , & ! Concentration d'equilibre des sables moyenne dans la section
        CoucheSed    , & ! Parametres sedimentaires des differentes couches
        Vit1         , & ! Cell velocity
        DebitFlux    , & ! Interface mass flow
        Sm0          , & ! Wetted surface at time T0
        Sm1          , & ! Wetted surface at time T1 (t+deltat)
        Pm1          , & ! Wetted perimeter at time T1 (t+deltat)
        FrottFlux    , & ! Friction at the interfaces
        DtCourlis    , & ! Timestep
        CL_Sable%Conc, & ! Sand concentration at the inlet (Dirichlet condition)
        ProfilCourlis, & ! Sedimentary profile
        ConsConv(2)  , & ! Sand transport parameters
        LimiteDepotG , & ! numero du point au dela duquel il peut y a voir depot ou erosion (1er pt immerge)
        LimiteDepotD , &
        QApportSable , & ! Contribution source term (kg/s/m)
        Erreur         &
        )

    else
      ! Solving transport sequentially (1:advection / 2:deposit / 3:erosion+diffusion)
      call compute_suspension(  &
        CVase         ,  & ! Concentration des vases en suspension
        CSable        ,  & ! Concentration des sables en suspension
        QVaseCouche   ,  & ! Flux de depot des vases par couche (> 0 depot, < 0 erosion)
        QSableCouche  ,  & ! Flux de depot des sables par couche (> 0 depot, < 0 erosion)
        QVase         ,  & ! Flux de depot des vases (> 0 depot, < 0 erosion)
        QSable        ,  & ! Flux de depot des sables (> 0 depot, < 0 erosion)
        QApportVase   ,  & ! Flux de d'apport lineaires des vases
        QApportSable  ,  & ! Flux de d'apport lineaires des sable
        TauH          ,  & ! Contrainte hydraulique locale (depend du tirant d'eau local)
        TauHMoy       ,  & ! Contrainte hydraulique moyenne dans la section
        TauHMax       ,  & ! Contrainte hydraulique maximale dans la section
        TauE          ,  & ! Contrainte hydraulique effective (depend du rayon hydr.)
        TauEMoy       ,  & ! Contrainte hydraulique effective moyenne ds section
        TauEMax       ,  & ! Contrainte hydraulique effective maximale ds section
        Ceq           ,  & ! Concentration d'equilibre des sables locale
        CeqMoy        ,  & ! Concentration d'equilibre des sables moyenne dans la section
        ProfilCourlis ,  & ! Profils sedimentaires
        CL_Vase       ,  & ! CL amont de la concentration en Vase
        CL_Sable      ,  & ! CL amont de la concentration en Sable
        Apport        ,  & ! Apports hydrauliques
        DtCourlis     ,  & ! Pas de temps
        Zsurf1        ,  & ! Cote de la surface libre
        Sm0           ,  & ! Surface mouillee a t
        Sm1           ,  & ! Surface mouillee a t+dt
        Vit1          ,  & ! Vitesse moyenne par section a t+dt
        ! ML: passage torrentiel
        DebitFlux     ,  & ! Flux de masse aux interface calculé par Mascaret
        FrottFlux     ,  &
        !
        Pm1           ,  & ! Perimetre mouille a t+dt
        ConsConv      ,  & ! parametres schema de convection
        CoucheSed     ,  & ! Parametres sedimentaires des differentes couches
        LimiteDepotG  ,  & ! numero du point au dela duquel il peut y a voir depot ou erosion (1er pt immerge)
        LimiteDepotD  ,  & ! numero du dernier pt pour lequel il peut y a voir depot ou erosion (dernier pt immerge)
        LimiteSable   ,  & ! % de sable a partir duquel la couche est traitee suivant les lois du sable
        Erreur        )

    end if
    If (Erreur%Numero /= 0) Then
      return
    Endif
  endif

!=========================================================================
! Bilan en masse et en volume
!=========================================================================
  Do i=1,size(ProfilCourlis)
    AbsProfCourlis(I) = ProfilCourlis(i)%Abs
  Enddo
  call Bilan_Courlis      (  &
    FluxVase          ,  & ! Bilan sur les flux de vases
    FluxSable         ,  & ! Bilan sur les flux de sables
    MasseVase         ,  & ! Bilan sur les masses de vases
    MasseSable        ,  & ! Bilan sur les masses de sables
    DepotCumulCouche  ,  & ! Depot cumule /profil et /couche (> 0 depot, < 0 erosion)
    VolSedDepot       ,  & ! Volume de sedimt depose depuis debut du calcul
    DeltaSurfaceSed   ,  & ! Variation de la surface sedimentaire
    CVase             ,  & ! Concentration des vases en suspension
    CSable            ,  & ! Concentration des sables en suspension
    QVaseCouche       ,  & ! Flux de depot des vases par couche (> 0 depot, < 0 erosion)
    QSableCouche      ,  & ! Flux de depot des sables par couche (> 0 depot, < 0 erosion)
    QVase             ,  & ! Flux de depot des vases (> 0 depot, < 0 erosion)
    QSable            ,  & ! Flux de depot des sables (> 0 depot, < 0 erosion)
    QApportVase       ,  & ! Flux de d'apport lineaires des vases
    QApportSable      ,  & ! Flux de d'apport lineaires des sables
    DtCourlis         ,  & ! Pas de temps
    ProfilCourlis     ,  & ! Profils sedimentaires
    AbsProfCourlis    ,  & ! Abscisse des sections de calcul (ProfilCourlis%Abs)
    Zsurf1            ,  & ! Cote de la surface libre
    Vit1              ,  & ! Vitesse moyenne par section
    Sm1               ,  & ! Surface mouillee
    CoucheSed         ,  & ! Parametres sedimentaires des differentes couches
    Erreur            )

  If (Erreur%Numero /= 0) Then
    return
  Endif

!=========================================================================
! Deallocation des tableaux locaux
!=========================================================================
  Deallocate (LimiteDepotG, LimiteDepotD)

!  Erreur%arbredappel = arbredappel_old

  return

End Subroutine Courlis
