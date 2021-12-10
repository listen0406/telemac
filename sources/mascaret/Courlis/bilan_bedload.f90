Subroutine Bilan_bedload (  &

    FluxVase            ,  & ! Bilan sur les flux de vases
    FluxSable           ,  & ! Bilan sur les flux de sables
    MasseVase           ,  & ! Bilan sur les masses de vases
    MasseSable          ,  & ! Bilan sur les masses de sables
    DepotCumulCouche    ,  & ! Depot cumule /profil et /couche (> 0 depot, < 0 erosion)
    VolSedDepot         ,  & ! Volume de sedimt depose depuis debut du calcul
    DeltaSurfaceSed     ,  & ! Variation de la surface sedimentaire
    CVase               ,  & ! Concentration des vases en suspension
    CSable              ,  & ! Concentration des sables en suspension
    QVaseCouche         ,  & ! Flux de depot des vases par couche (> 0 depot, < 0 erosion)
    QSableCouche        ,  & ! Flux de depot des sables par couche (> 0 depot, < 0 erosion)
    QSed                ,  & ! Debit solide en charriage
    QSable              ,  & ! Flux de depot des sables (> 0 depot, < 0 erosion)
    QApportVase         ,  & ! Flux de d'apport lineaires des vases
    QApportSable        ,  & ! Flux de d'apport lineaires des sables
!    DeltaH              ,  & ! Variation de hauteur sedimentaire en chaque point des profils
    Dt                  ,  & ! Pas de temps
    ProfilCourlis       ,  & ! Profils sedimentaires
    Absc                ,  & ! Abscisse des sections de calcul (ProfilCourlis%Abs)
    Zsurf               ,  & ! Cote de la surface libre
    Vit                 ,  & ! Vitesse moyenne par section
    Sm                  ,  & ! Surface mouillee
    CoucheSed           ,  & ! Parametres sedimentaires des differentes couches
    Erreur              )


!*************************************************************************
!  PROGICIEL : COURLIS           Ch. BERTIER
!
!  VERSION : 4.0       07/2003		Copyright EDF-CETMEF
!
!*************************************************************************
!=========================================================================
!
!  Fonction :	Calcul du bilan sedimentaire en masse
!  --------
!
!  Sous-programme appelant : Courlis
!  -----------------------
!
!  Sous-programme appele :
!  ---------------------
!
!=========================================================================

use M_PRECISION           ! Definition de la precision DOUBLE ou SIMPLE
use M_PARAMETRE_C         ! Definition des constante tq EPS*, W0, ...
use M_CONSTANTES_CALCUL_C ! Constantes num, phys et info

use M_PROFIL_COURLIS_T    ! Definition du type PROFIL_COURLIS_T
use M_COUCHE_T            ! Definition du type COUCHE_T
use M_BILAN_FLUX_T        ! Definition du type BILAN_FLUX_T
use M_BILAN_MASSE_T       ! Definition du type BILAN_MASS_T

use M_ERREUR_T            ! Type ERREUR_T
use M_MESSAGE_C           ! Messages d'erreur
use M_TRAITER_ERREUR_I    ! Traitement de l'errreur

use M_MY_GLOBAL_VAR_SED

!=========================================================================
! DECLARATIONS
!=========================================================================

!.. Implicit Declarations ..
  implicit none

! Variables d'entree
  real(DOUBLE), intent(in) :: Dt

  real(DOUBLE)           , dimension(:)  , intent(in) :: Zsurf, Vit, Sm
  real(DOUBLE)           , dimension(:)  , intent(in) :: CVase, CSable
  real(DOUBLE)           , dimension(:,:), intent(in) :: QVaseCouche
  real(DOUBLE)           , dimension(:,:), intent(in) :: QSableCouche
  real(DOUBLE)           , dimension(:)  , intent(in) :: QSable, Qsed
  real(DOUBLE)           , dimension(:)  , intent(in) :: QApportVase
  real(DOUBLE)           , dimension(:)  , intent(in) :: QApportSable
!  real(DOUBLE)           , dimension(:,:), intent(in) :: DeltaH
  type(COUCHE_T)         , dimension(:)  , intent(in) :: CoucheSed
  type(PROFIL_COURLIS_T) , dimension(:)  , intent(in) :: ProfilCourlis
  real(DOUBLE)           , dimension(:)  , intent(in) :: Absc

! Variables de sortie
  type(BILAN_FLUX_T)                  , intent(  out) :: FluxVase, FluxSable
  type(BILAN_MASSE_T)                 , intent(inout) :: MasseVase, MasseSable
  real(DOUBLE)        , dimension(:)  , intent(  out) :: DeltaSurfaceSed
  real(DOUBLE)        , dimension(:,:), intent(inout) :: DepotCumulCouche
  real(DOUBLE)                        , intent(inout) :: VolSedDepot

! Variables locales
  integer :: i, j, k     ! Compteurs
  integer :: NbProfil    ! Nombre de sections de calcul
  integer :: NbCouche    ! Nombre de couches sedimentaires
  real(DOUBLE) :: Err

  real(DOUBLE) :: MasseVaseEauPrec, MasseSableEauPrec ! Masse de sediment presente dans l'eau au pas de tps precedent

  real(DOUBLE), dimension(:)  , allocatable :: Yi,Yj                                   ! abscisse longitudinale
  integer, dimension(:)  , allocatable :: NPt                                   ! abscisse longitudinale
  real(DOUBLE), dimension(:), allocatable :: FluxVaseCouche, FluxSableCouche

! Traitement des erreurs
  type(ERREUR_T), intent(inout) :: Erreur
  integer                       :: retour             ! Code de retour de la fonction read, allocate
!  character(132)                :: arbredappel_old    ! Ancien arbre d'appel  ! PU2017 : Mise en commentaire

!=========================================================================

  Erreur%Numero = 0
!  arbredappel_old    = trim(Erreur%arbredappel)  ! PU2017 : Mise en commentaire
  Erreur%arbredappel = trim(Erreur%arbredappel)//'=>Bilan'


!=========================================================================
! Initialisation
!=========================================================================

  NbProfil = size(Absc)
  NbCouche = size(CoucheSed)


!=========================================================================
! Allocation des tableaux locaux
!=========================================================================
  Allocate(FluxVaseCouche(NbCouche),STAT=retour)
  If (retour /= 0) Then
    Erreur%Numero = 5
    Erreur%ft   = err_5
    Erreur%ft_c = err_5c
    call TRAITER_ERREUR (Erreur, 'FluxVaseCouche')
    return
  End if

  Allocate(FluxSableCouche(NbCouche),STAT=retour)
  If (retour /= 0) Then
    Erreur%Numero = 5
    Erreur%ft   = err_5
    Erreur%ft_c = err_5c
    call TRAITER_ERREUR (Erreur, 'FluxSableCouche')
    return
  End if

  Allocate(Yi(NbProfil+1),STAT=retour)
  Allocate(Yj(NbProfil+1),STAT=retour)
  Allocate(NPt(NbProfil),STAT=retour)

!=========================================================================
!	Calcul des flux
!=========================================================================

! Initialisation
  FluxSable%Apport = W0
  FluxSable%Depot  = W0
  Yj = ProfilCourlis%Abs
  Do i = 1, NbProfil
    Yi(i+1) = Yj(i)
    NPt(i) = ProfilCourlis(i)%NbPoint
  Enddo
  Yi(1) = Yi(3) - (Yi(3) - Yi(2))

! Flux de sediment entrant dans le bief
  FluxSable%Entrant = Qsed(1)
  FluxSable%Sortant = Qsed(NbProfil+1)
  MasseSable%Entrant = MasseSable%Entrant + FluxSable%Entrant * Dt
  MasseSable%Sortant = MasseSable%Sortant + FluxSable%Sortant * Dt

! Bilan sur les evolutions
  MasseSable%DepotCouche(1) = MasseSable%DepotCouche(1) + &
                              Vsed(1) * (Yj(2) - Yj(1)) / W2
  Do i = 2, NbProfil-1
    FluxSable%Apport = FluxSable%Apport + QApportSable(i)
    MasseSable%DepotCouche(1) = MasseSable%DepotCouche(1) + &
                               Vsed(i) * (Yj(i+1) - Yj(i))
  Enddo
  MasseSable%DepotCouche(1) = MasseSable%DepotCouche(1) + &
                              Vsed(NbProfil) * (Yj(NbProfil) - Yj(NbProfil-1)) / W2



  Deallocate(FluxVaseCouche, FluxSableCouche)
  Deallocate(Yi,Yj,NPt)

!  Erreur%arbredappel = arbredappel_old

  Return

End Subroutine Bilan_bedload
