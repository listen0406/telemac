Subroutine  LecParamSedim ( &

  UniteListing      , & ! Unite logique fichier listing
  FichierSedim      , & ! Fichier contenant les donnees sedim. rel. a ch. couche + donnees concernant la stabilite des berges
  ImpressionSedim   , &
  NbCouches         , & ! Nb de couches sedimentaires
  CoucheSed         , & ! variable contenant ttes les donnees rel. a ch. couche
  Talus             , & ! variable contenant ttes les donnees rel. aux talus
  LimiteSable       , & ! % de sable a part. dql la couche est traitee suivant les lois du sable
  ConsConv          , & ! parametres schema de convection (vase et sable)
!  FracH             , & ! MS2018: nouvelle variable, clipping evolution pourcentage de la hauteur d eau
  MOTINT            , &
  MOTREA            , &
  MOTCAR            , &
  ADRESS            , &
  MOTLOG            , &
  Erreur            )

!*************************************************************************
!  PROGICIEL : COURLIS           Ch. BERTIER, F. DELHOPITAL - M. Jodeau
!
!  VERSION : 5.1       08-2009  Copyright EDF-CETMEF
!
!*************************************************************************
!=========================================================================
!  Fonction : Lecture des caracteristiques des sediments en place
!  --------
!
!  Sous-programme appelant : Pretrait_Courlis
!  -----------------------
!
!  Sous-programme appele : - LecFichierSedim
!  ---------------------
!
!=========================================================================


!=========================================================================
! DECLARATIONS
!=========================================================================

use M_MY_GLOBAL_VAR_SED
use M_PRECISION           ! Definition de la precision DOUBLE ou SIMPLE
use M_CONSTANTES_CALCUL_C ! Constantes num, phys et info
use M_FICHIER_T           ! Definition du type FICHIER_T

use M_COUCHE_T            ! Definition du type COUCHE_T
use M_TALUS_T             ! Definition du type TALUS_T
use M_CONSTANTES_TRACER_T ! parametres schema de convection
use M_LecFichierSedim_I   ! Interface de sous-programme

use M_ERREUR_T            ! Type ERREUR_T
use M_MESSAGE_C           ! Messages d'erreur
use M_MESSAGE_TRACER_C    ! Messages d'erreur
use M_TRAITER_ERREUR_I    ! Traitement de l'erreur

!.. Implicit Declarations ..
  implicit none

! Variables d'entree
  integer , intent(in   ) :: UniteListing
  logical , intent(in   ) :: ImpressionSedim

  integer           , dimension(:)  , intent(in   ) :: MOTINT
  logical           , dimension(:)  , intent(in   ) :: MOTLOG
  real(DOUBLE)      , dimension(:)  , intent(in   ) :: MOTREA
  character(LEN=144), dimension(:)  , intent(in   ) :: MOTCAR
  integer           , dimension(:,:), intent(in   ) :: ADRESS

  type(FICHIER_T)     , intent(inout) :: FichierSedim

! Variables de sortie
  integer                     , intent(  out) :: NbCouches
  type(TALUS_T)               , intent(  out) :: Talus
  real(DOUBLE)                , intent(  out) :: LimiteSable
  type(COUCHE_T), dimension(:), pointer       :: CoucheSed
  type(CONSTANTES_TRACER_T)   , intent(  out) :: ConsConv(2)

! MS2018: Nouvelles variables
!  real(DOUBLE)               , intent(  out) :: FracH

! Variables locales
  integer      :: ModeParamSedim ! Mode d'entree des parametres sedimentaires
                                 ! (par fichier ou par l'interface)
  integer      :: iCouche        ! Compteur de couche
  real(DOUBLE) :: ValSum         ! Sum of values for making tests


! Traitement des erreurs
  integer   :: retour   ! Code de retour de la fonction read
!  character(132) :: arbredappel_old ! Arbre d'appel initial  ! PU2017 : Mise en commentaire
  type(ERREUR_T), intent(inout) :: Erreur

! VARIABLES POUR DAMOCLE
! ---------------------
!  integer, parameter :: NMAX = 10000               ! PU2017 : Mise en commentaire
!  integer, parameter :: LANGUE_FRANCAISE = 1       ! PU2017 : Mise en commentaire
!  integer, parameter :: langue = LANGUE_FRANCAISE  ! PU2017 : Mise en commentaire
!  logical, parameter :: impression_doc = .false.   ! PU2017 : Mise en commentaire

!  type(FICHIER_T)    :: fichier_listing_damoc = FICHIER_T(9,"listing_tracer.damoc")

!  character(LEN=72) , dimension(4,NMAX,2) :: MOTCLE  ! PU2017 : Mise en commentaire
!  character(LEN=144), dimension(NMAX)     :: MOTCAR
!  logical           , dimension(NMAX)     :: MOTLOG
!  integer           , dimension(NMAX)     :: MOTINT
!  integer           , dimension(4,NMAX)   :: ADRESS
!  integer           , dimension(4,NMAX)   :: DIMENS  ! PU2017 : Mise en commentaire
!  integer           , dimension(4,NMAX)   :: TROUVE  ! PU2017 : Mise en commentaire
!  real(DOUBLE)      , dimension(NMAX)     :: MOTREA

!.. External Calls ..

!MS2018 ==> ajout d'une variable warning pour les diametres
  integer    :: warning

!=========================================================================
! INITIALISATION
!=========================================================================

  Erreur%Numero = 0
!  arbredappel_old = trim(Erreur%arbredappel)  ! PU2017 : Mise en commentaire
  Erreur%arbredappel = trim(Erreur%arbredappel)//'=>LecParamSedim'

!  If(ImpressionSedim) write(UniteListing,2000)

!=========================================================================
! CHOIX DU MODE DE SAISIE
!=========================================================================

  ModeParamSedim = MOTINT(ADRESS(1,600))

!=========================================================================
! TRAITEMENT DES DONNEES EN FONCTION DU MODE DE SAISIE
!=========================================================================

! SAISIE PAR FICHIER => APPEL DU SS-PROG LecFichierSedim
! ------------------------------------------------------
  ModeSaisie: If (ModeParamSedim == SAISIE_PAR_FICHIER) Then

    FichierSedim%Nom = MOTCAR(ADRESS(4,600))

!   If (ImpressionSedim) write(UniteListing,2001) FichierSedim%Nom

    call LecFichierSedim ( FichierSedim, &
                           NbCouches   , &
                           CoucheSed   , &
                           Talus       , &
                           LimiteSable , &
                           ConsConv    , &
                           Erreur      )


    If (Erreur%numero /= 0) return


  ! SAISIE AU CLAVIER => ENREGISTREMENT A PARTIR DES MOTS-CLES SAUVEGARDEES PAR L'IHM
  ! ---------------------------------------------------------------------------------
  ElseIf (ModeParamSedim == SAISIE_PAR_CLAVIER) Then

    If (ImpressionSedim) Then
      !write(UniteListing,2002)
      !write(UniteListing,2003)
    Endif

    ! Nombre de couches
    !------------------
    NbCouches = MOTINT(ADRESS(1,601))
    If (NbCouches < 1) Then
      Erreur%Numero = 408
      Erreur%ft   = err_408
      Erreur%ft_c = err_408c
      call TRAITER_ERREUR (Erreur, 'Le nombre de couches', 'au moins egal a 1')
      return
    ElseIf(NbCouches > 6) Then
      Erreur%Numero = 408
      Erreur%ft   = err_408
      Erreur%ft_c = err_408c
      call TRAITER_ERREUR (Erreur, 'Le nombre de couches', ' au maximum de 6')
      return
    Endif

    ! Allocation de memoire du tableau des couches de sediments
    !----------------------------------------------------------
    allocate (CoucheSed(NbCouches), STAT = retour)
    If (retour /= 0) Then
      Erreur%Numero = 5
      Erreur%ft   = err_5
      Erreur%ft_c = err_5c
      call TRAITER_ERREUR (Erreur, 'CoucheSed (couches de sediments)')
      return
    Endif

    ! Boucle de definition des parametres de couches de sediments
    !------------------------------------------------------------------
    Do iCouche = 1, NbCouches
      CoucheSed(iCouche)%Nom    = MOTCAR(ADRESS(4,601)+iCouche-1)(1:30)
      CoucheSed(iCouche)%Cfond  = MOTREA(ADRESS(2,601)+iCouche-1)
      CoucheSed(iCouche)%Psable = MOTREA(ADRESS(2,602)+iCouche-1)
      CoucheSed(iCouche)%D50    = MOTREA(ADRESS(2,603)+iCouche-1)
      CoucheSed(iCouche)%Wc     = MOTREA(ADRESS(2,604)+iCouche-1)
      CoucheSed(iCouche)%TauCE  = MOTREA(ADRESS(2,605)+iCouche-1)
      CoucheSed(iCouche)%MPart  = MOTREA(ADRESS(2,606)+iCouche-1)
      CoucheSed(iCouche)%Kp     = MOTREA(ADRESS(2,607)+iCouche-1)
      CoucheSed(iCouche)%Kt     = MOTREA(ADRESS(2,608)+iCouche-1)
      CoucheSed(iCouche)%TauCD  = 0.    ! nul sauf pour iCouche = 1 (cf. dessous)
    Enddo

    ! Vitesse de chute des vases (Couche No. 1)
    !------------------------------------------
    CoucheSed(1)%Wc    = MOTREA(ADRESS(2,609))
    CoucheSed(1)%TauCD = MOTREA(ADRESS(2,610))

    ! Pourcentage critique de sable
    !------------------------------
    LimiteSable   = MOTREA(ADRESS(2,611))

    !---BEDLOAD PARAMETERS
    bedload_option = MOTLOG(ADRESS(3,667))
    write(*,*)
    if (bedload_option) then
      write(*,"(A)") " ========== Bedload is active =========="
      !---Global parameters
      porosite = MOTREA(ADRESS(2,673))
      without_voids = MOTLOG(ADRESS(3,674))
      debug_bedload = MOTLOG(ADRESS(3,676))
      equilibrium_slope_option = MOTLOG(ADRESS(3,677))
      equilibrium_slope = MOTREA(ADRESS(2,678))
      strickler_slope_option = MOTLOG(ADRESS(3,663))
      round_slope_option = MOTLOG(ADRESS(3,679))
      round_precision = MOTINT(ADRESS(1,680))

      !---Transport law parameters
      d84 = MOTREA(ADRESS(2,664))
      dm  = MOTREA(ADRESS(2,665))
      d16 = MOTREA(ADRESS(2,666))
      bedload_transport_law = MOTINT(ADRESS(1,672))
      write(*,"(A)", advance='no') " Transport law is "
      select case (bedload_transport_law)
        case(1)
          write(*,"(A)") "Meyer-Peter-Mueller"
          call checkDvalue("Dm", dm, 1.1D0, CoucheSed(1)%D50)
        case(2)
          write(*,"(A)") "Lefort 2014"
          call checkDvalue("D16", d16, 0.5D0, CoucheSed(1)%D50)
          call checkDvalue("Dm", dm, 1.1D0, CoucheSed(1)%D50)
          call checkDvalue("D84", d84, 2.1D0, CoucheSed(1)%D50)
          qstar_option = MOTLOG(ADRESS(3,675))
        case(3)
          write(*,"(A)", advance='no') "Recking 2013"
          call checkDvalue("Dm", dm, 1.1D0, CoucheSed(1)%D50)
          call checkDvalue("D84", dm, 2.1D0, CoucheSed(1)%D50)
        case(4)
          write(*,"(A)", advance='no') "Recking 2015 "
          call checkDvalue("Dm", dm, 1.1D0, CoucheSed(1)%D50)
          call checkDvalue("D84", dm, 2.1D0, CoucheSed(1)%D50)
          recking_morpho = MOTINT(ADRESS(1,681))
          recking_q_star_option = MOTLOG(ADRESS(3,682))
      end select
      write(*,"(A)")" ======================================="
    else
      write(*,"(A)")" ========= Bedload is inactive ========="
    end if

    !---SUSPENSION PARAMETERS
    suspension_option = MOTLOG(ADRESS(3,668))
    write(*,*)
    if (suspension_option) then
      write(*,"(A,L1)") " ======== Suspension is active  ========"
      tau_option = MOTLOG(ADRESS(3,608))
      write(*,"(A,L1)") " Tau option = ", tau_option
      depot_implicite = MOTLOG(ADRESS(3,609)) ! ML: schema implicite pour le depot
      write(*,"(A,L1)") " Implicit deposit  = ", depot_implicite
      write(*,"(A,L1)") " ======================================="
    else
      write(*,"(A,L1)") " ======= Suspension is inactive  ======="
    end if

    sediment_slide_option = MOTLOG(ADRESS(3,669))
    WRITE(*,*)
    WRITE(*,"(A,L1)")" sediment slide option : ", sediment_slide_option

    !---PLANIMETRY PARAMETERS
    clipping_option = MOTLOG(ADRESS(3,670))
    write(*,*)
    write(*,"(A)") " ======= Planimetry parameters  ========"
    if (clipping_option) then
      write(*,'(A)') " Clipping si relative to water height"
      FracH = MOTREA(ADRESS(2,662))
      WRITE(*,"(A,E10.4)") " Relative clipping = ", FracH
      write(*,"(A)") " ======================================="
    else
      absolute_clip = MOTREA(ADRESS(2,671))
      write(*,'(A)') " Clipping si absolute"
      write(*,"(A,E10.4)") " Absolute clipping = ", absolute_clip
    end if
    write(*,"(A)") " ======================================="

    !----Convection/Dispersion
    !---Lecture des paramètres pour les vases
    ConsConv(1)%Scheconv         = MOTINT(ADRESS(1,701))
    ConsConv(1)%ParamW           = MOTREA(ADRESS(2,701))
    ConsConv(1)%Conv             = MOTLOG(ADRESS(3,701))
    ConsConv(1)%Diff             = .true.
    ConsConv(1)%OptionCalculDisp = MOTINT (ADRESS(1,702))
    ConsConv(1)%LimiteurPente    = MOTLOG(ADRESS(3,703))
    ConsConv(1)%CoefDiffu(1)     = MOTREA (ADRESS(2,618))
    ConsConv(1)%CoefDiffu(2)     = MOTREA (ADRESS(2,653))
    ConsConv(1)%OrdreVF          = MOTINT(ADRESS(1,840))

    !---Lecture des paramètres pour les sables
    ConsConv(2)%Scheconv         = MOTINT(ADRESS(1,701))
    ConsConv(2)%ParamW           = MOTREA(ADRESS(2,701))
    ConsConv(2)%Conv             = MOTLOG(ADRESS(3,701))
    ConsConv(2)%Diff             = .true.
    ConsConv(2)%OptionCalculDisp = MOTINT (ADRESS(1,702))
    ConsConv(2)%LimiteurPente    = MOTLOG(ADRESS(3,703))
    ConsConv(2)%CoefDiffu(1)     = MOTREA (ADRESS(2,652))
    ConsConv(2)%CoefDiffu(2)     = MOTREA (ADRESS(2,654))
    ConsConv(2)%OrdreVF          = MOTINT(ADRESS(1,840))

    if (ConsConv(1)%Scheconv > 5) Then
      ! ML: Scheconv = 5 pour le cas du passage torrentiel
      Erreur%Numero = 508
      Erreur%ft   = err_508
      Erreur%ft_c = err_508c
      call TRAITER_ERREUR  (Erreur, 'Schema de convection', '< ou egal a 5')
      return
    endif

    if (ConsConv(1)%OrdreVF > 3) Then
      Erreur%Numero = 508
      Erreur%ft   = err_508
      Erreur%ft_c = err_508c
      call TRAITER_ERREUR  (Erreur, 'Ordre du schema VF', '< ou egal a 3')
      return
    endif

    if ((ConsConv(1)%ParamW < -1).or.(ConsConv(1)%ParamW > 1)) Then
      Erreur%Numero = 508
      Erreur%ft   = err_508
      Erreur%ft_c = err_508c
      call TRAITER_ERREUR  (Erreur, 'Parametre W', 'compris entre -1 et 1')
      return
    endif

    ! Definition des talus
    !---------------------
    Talus%Modele  = MOTINT(ADRESS(1,602))
    Talus%PstabI  = MOTREA(ADRESS(2,612))
    Talus%PstabE  = MOTREA(ADRESS(2,613))

    ! Allocation de memoire du tableau des talus
    !-------------------------------------------
    allocate (Talus%Gamma(NbCouches),STAT = retour)
    If (retour /= 0) Then
      Erreur%Numero = 5
      Erreur%ft   = err_5
      Erreur%ft_c = err_5c
      call TRAITER_ERREUR (Erreur, 'Talus%Gamma(poids volum. des sed.)')
      return
    Endif

    ! Initialisation avant lecture
    Talus%Lambda   = -1.
    Talus%ResRed   = -1.
    Talus%GammaW   = -1.
    Talus%Gamma(:) = -1.

    ! Lecture des parametres necessaires a l'utilisation du modele de mecanique des sols
    !-----------------------------------------------------------------------------------
    If (Talus%Modele == MODELE_TALUS_GLISSEMENT) Then

      ValSum = 0.

      ! Lecture des parametres
      Talus%Lambda = MOTREA(ADRESS(2,614))
      Talus%ResRed = MOTREA(ADRESS(2,615))
      Talus%GammaW = MOTREA(ADRESS(2,616))
      Do iCouche = 1, NbCouches
        Talus%Gamma(iCouche) = MOTREA(ADRESS(2,617)+iCouche-1)
        ValSum = Talus%Gamma(iCouche) + ValSum
      Enddo

      ! Message d'erreur si ces parametres sont absents du fichier des mots-cle
      ValSum = Talus%Lambda + Talus%ResREd + Talus%GammaW + ValSum
      If (ValSum <= -1.) Then
        Erreur%Numero   = 409
        Erreur%ft   = err_409
        Erreur%ft_c = err_409c
        call TRAITER_ERREUR (Erreur, 'Parametres de meca. sols ', &
                             'absents du fichier des mots-cle.')
        return
      Endif

    Else

      Talus%Lambda = 0.
      Talus%ResRed = 0.
      Talus%GammaW = 0.
      Do iCouche = 1, NbCouches
        Talus%Gamma(iCouche) = 0.
      Enddo

    Endif

  ! TRAITEMENT DES ERREURS SUR LE MODE DE SAISIE
  ! --------------------------------------------
  Else

    Erreur%Numero = 410
    Erreur%ft   = err_410
    Erreur%ft_c = err_410c
    call TRAITER_ERREUR (Erreur, 'les parametres sedimentaires')
    return

  ! FIN CHOIX MODE DE SAISIE
  ! ----------------------
  End if ModeSaisie

!============================================================================
! VERIFICATION SUR LE POURCENTAGE DE SABLE DES PREMIERES COUCHES DE SEDIMENTS
!============================================================================
  If (suspension_option) Then
    If (CoucheSed(1)%Psable /= 0.) Then
      Erreur%ft   = err_408
      Erreur%ft_c = err_408c
      call TRAITER_ERREUR (Erreur, 'Le % de sable de la couche 1 ', &
                                   '(depot des vases) egal a 0.')
      return
    ElseIf (CoucheSed(2)%Psable /= 100.) Then
      Erreur%Numero = 408
      Erreur%ft   = err_408
      Erreur%ft_c = err_408c
      call TRAITER_ERREUR (Erreur, 'Le % de sable de la couche 2 ', &
                                   '(depot des sables) egal a 100.')
      return
    Endif
  Endif

  return

!=========================================================================
! SERIE DE FORMATS
!=========================================================================

!=========================================================================
! FIN DU SOUS-PROGRAMME
!=========================================================================
End Subroutine LecParamSedim

subroutine checkDvalue(Dname, D, coef, d50)
  use M_PRECISION
  implicit none
  character(len=*) :: Dname
  real(DOUBLE) :: D, coef, d50

  if (D == 0.0D0) then
    D = coef * D50
    write(*,"(1X,A,A,E10.3,A)") Dname, " =", D, " (computed using D50)"
  else
    write(*,"(1X,A,A,E10.3)") Dname, " =", D
  end if

end subroutine checkDvalue