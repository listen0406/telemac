Subroutine Sedimento (  &
     
     QVaseCouche    ,  & ! Flux de depot des vases par couche (> 0 depot, < 0 erosion)
     QSableCouche   ,  & ! Flux de depot des sables par couche (> 0 depot, < 0 erosion)
     TauH           ,  & ! Contrainte hydraulique locale (depend du tirant d'eau local)
     TauHMoy        ,  & ! Contrainte hydraulique moyenne dans la section
     TauHMax        ,  & ! Contrainte hydraulique maximale dans la section
     TauE           ,  & ! Contrainte hydraulique effective (depend du rayon hydr.)
     TauEMoy        ,  & ! Contrainte hydraulique effective moyenne ds section
     TauEMax        ,  & ! Contrainte hydraulique effective maximale ds section
     Ceq            ,  & ! Concentration d'equilibre des sables locale
     CeqMoy         ,  & ! Concentration d'equilibre des sables moyenne dans la section
     ProfilCourlis  ,  & ! Profils sedimentaires
     NbProfil       ,  & ! Nombre de profils
     CoucheSed      ,  & ! Parametres sedimentaires des differentes couches
     NbCouche       ,  & ! Nombre de couches
     CVase          ,  & ! Concentration des vases en suspension
     CSable         ,  & ! Concentration des sables en suspension
     Dt             ,  & ! Pas de temps
     Zsurf          ,  & ! Cote de la surface libre
     Vitesse        ,  & ! Vitesse moyenne par section
     SurfMouil      ,  & ! Surface mouillee
     PerimMouil     ,  & ! Perimetre mouille
     FrottFlux      ,  & ! ML
     LimiteDepotG   ,  & ! numero du point au dela duquel il peut y a voir depot ou erosion (1er pt immerge)
     LimiteDepotD   ,  & ! numero du dernier pt pour lequel il peut y a voir depot ou erosion (dernier pt immerge)
     LimiteSable    ,  & ! % de sable a partir duquel la couche est traitee suivant les lois du sable
     Erreur         )

  !*************************************************************************
  !  PROGICIEL : COURLIS           P. UNG
  !
  !  VERSION : 8.2       2017  Copyright EDF-CETMEF
  !
  !*************************************************************************
  !=========================================================================
  !  Fonction : Calcul des flux sedimentaire a l'equilibre, resolution de
  !  --------   l'equation d'Exner (avec un decentrement adaptatif selon
  !             le regime de l'ecoulement amont-aval) et calcul d'evolution
  !             des fonds
  !
  !  Sous-programme appelant :
  !  -----------------------
  !
  !  Sous-programme appele :
  !  ---------------------
  !
  !  Commentaires :
  !  ------------
  !
  !=========================================================================

  use M_PRECISION         ! Definition de la precision DOUBLE ou SIMPLE
  use M_PARAMETRE_C       ! Definition des constante tq EPS*, W0, ...
  use M_PROFIL_COURLIS_T  ! Definition du type PROFIL_COURLIS
  use M_COUCHE_T          ! Definition du type COUCHE_T
  use M_MY_GLOBAL_VAR_SED, only: tau_option, implicit_deposit, non_cohesive_sed, &
                                 tauE_froude_scheme, DeltaH, C_fluvial, C_torrential

  use M_ERREUR_T          ! Type ERREUR_T
  use M_MESSAGE_C         ! Messages d'erreur
  use M_TRAITER_ERREUR_I  ! Traitement de l'erreur

  !=========================================================================
  ! DECLARATIONS
  !=========================================================================

  !.. Implicit Declarations ..
  implicit none

  ! Variables d'entree
  real(DOUBLE)        :: Dt
  integer, intent(in) :: NbProfil
  integer, intent(in) :: NbCouche

  type(COUCHE_T),         dimension(:) , intent(in   )  :: CoucheSed
  real(DOUBLE),           dimension(:) , intent(inout)  :: CVase, CSable
  real(DOUBLE),           dimension(:) , intent(in   )  :: Zsurf, Vitesse
  real(DOUBLE),           dimension(:) , intent(in   )  :: SurfMouil
  real(DOUBLE),           dimension(:) , intent(in   )  :: PerimMouil
  real(DOUBLE),           dimension(:) , intent(in   )  :: FrottFlux ! ML
  real(DOUBLE)                         , intent(in   )  :: LimiteSable
  integer,                dimension(:) , intent(in   )  :: LimiteDepotG
  integer,                dimension(:) , intent(in   )  :: LimiteDepotD
  type(PROFIL_COURLIS_T), dimension(:) , intent(inout)  :: ProfilCourlis

  ! Variables de sortie
  real(DOUBLE), dimension(:,:), intent(inout) :: QVaseCouche, QSableCouche
  real(DOUBLE), dimension(:,:), intent(  out) :: TauH, TauE, Ceq
  real(DOUBLE), dimension(:)  , intent(  out) :: TauHMoy, TauHMax
  real(DOUBLE), dimension(:)  , intent(  out) :: TauEMoy, TauEMax
  real(DOUBLE), dimension(:)  , intent(  out) :: CeqMoy

  ! Variables locales
  integer                                 :: i, j, k, kk
  integer                                 :: NPt                                      ! Nombre de point de la section en travers i
  real(DOUBLE)                            :: Rho, RhoS, W52, W14                      ! constantes du calcul
  real(DOUBLE)                            :: V, Sm, Rh, Rh43, Rh13, Zsl, H            ! variables hydrauliques du profil
  real(DOUBLE)                            :: Cv, Cs                                   ! concentrations en suspension au profil i
  real(DOUBLE)                            :: dxj                                      ! pas d'abscisse angulaire du profil
  real(DOUBLE)                            :: ldv, lds                                 ! sommes des dxj  
  real(DOUBLE), dimension(:), allocatable :: dx                                       ! tableau des dxj
  real(DOUBLE)                            :: Kp, Kt, Tce, M, d50, Cf, W, Tcd, Ps      ! parametres sedimentaires de la couche affleurante
  real(DOUBLE)                            :: TaH, TauHMa, TauHMo                      ! variables intermediaires de calcul
  real(DOUBLE)                            :: TaE, TauEMo, TauEMa                      ! variables intermediaires de calcul
  real(DOUBLE)                            :: V2, F2, TAUFD ! froude et contrainte décalée
  real(DOUBLE)                            :: Qv, Ce, CeqMo                            ! variables intermediaires de calcul
  real(DOUBLE)                            :: Flux                                     ! variables intermediaires de calcul
  real(DOUBLE)                            :: Depo, HDepo, VolDep                      ! variables intermediaires de calcul (flux, volume, hauteur de depot)
  real(DOUBLE)                            :: Eros, HEros                              ! variables intermediaires de calcul (flux, hauteur d'erosion)
  real(DOUBLE)                            :: VolPot                                   ! Volume erodable potentiel (si la couche n'est pas limitee en epaisseur)
  real(DOUBLE)                            :: VolDis                                   ! Volume de sediment disponible pour l'erosion
  real(DOUBLE)                            :: z_ref                                    ! point bas des interfaces sedimentaires
  logical                                 :: Vaseux                                   ! a vrai si la couche suit les lois des vases
  real(DOUBLE), dimension(:), allocatable :: Xj                                       ! abscisse transversale du profil en cours et nombre de Froude
  integer     , dimension(:), allocatable :: Couche                                   ! numero de la 1ere couche non vide en chaque point de profil
  real(DOUBLE), dimension(:), allocatable :: ErosPot                                  ! flux d'erosion potentiel en chaque pt du profil
  real(DOUBLE) :: downwind_weight, centered_weight

  ! Traitement des erreurs
  type(ERREUR_T), intent(inout) :: Erreur
  integer                       :: retour            ! Code de retour de la fonction read, allocate
  character(132)                :: arbredappel_old   ! Ancien arbre d'appel

  !=========================================================================

  !=========================================================================
  ! Initialisations
  !=========================================================================

  Erreur%Numero = 0
  arbredappel_old    = trim(Erreur%arbredappel)
  Erreur%arbredappel = trim(Erreur%arbredappel)//'=>Sedimento'

  ! Initialisations des constantes
  ! ------------------------------
  Rho  = 1000._DOUBLE
  RhoS = 2600._DOUBLE
  W52  = 2.5_DOUBLE
  W14  = 0.25_DOUBLE
  Tcd  = CoucheSed(1)%TauCD

  !=========================================================================
  ! Boucle sur les profils
  !=========================================================================
  Do i = 2, NbProfil-1

     ! Initialisations
     TauHMa = W0
     TauHMo = W0
     TauEMa = W0
     TauEMo = W0
     CeqMo  = W0

     ! Allocation de memoire des tableaux locaux
     ! -----------------------------------------
     NPt = ProfilCourlis(i)%NbPoint

     allocate(Xj(NPt),STAT=retour)
     If (retour /= 0) Then
        Erreur%Numero = 5
        Erreur%ft   = err_5
        Erreur%ft_c = err_5c
        call TRAITER_ERREUR (Erreur, 'Xj')
        !      return
     Endif

     allocate(dx(NPt),STAT=retour)
     If (retour /= 0) Then
        Erreur%Numero = 5
        Erreur%ft   = err_5
        Erreur%ft_c = err_5c
        call TRAITER_ERREUR (Erreur, 'dx')
        !      return
     Endif

     allocate(Couche(NPt),STAT=retour)
     If (retour /= 0) Then
        Erreur%Numero = 5
        Erreur%ft   = err_5
        Erreur%ft_c = err_5c
        call TRAITER_ERREUR (Erreur, 'Couche')
        !      return
        !      stop 123
     Endif

     allocate(ErosPot(NPt),STAT=retour)
     If (retour /= 0) Then
        Erreur%Numero = 5
        Erreur%ft   = err_5
        Erreur%ft_c = err_5c
        call TRAITER_ERREUR (Erreur, 'ErosPot')
        !      return
     Endif

     ! Conditions hydrauliques dans la section
     V = Vitesse(i)
     Sm = SurfMouil(i)
     If (Sm < W0) Then
        Erreur%Numero = 415
        Erreur%ft   = err_415
        Erreur%ft_c = err_415c
        call TRAITER_ERREUR (Erreur, i)
        !      return
     Endif
     Rh = max(Sm/PerimMouil(i), EPS8)
     Rh43 = Rh**(4._DOUBLE/3._DOUBLE)
     Rh13 = Rh**(1._DOUBLE/3._DOUBLE)
     Zsl = Zsurf(i)

     Cv = CVase(i)
     Cs = CSable(i)

     ! Initialisation des variables aux points de la section en travers
     Do j = 1,NPt
        TauH(j,i)  = W0
        TauE(j,i)  = W0
        Ceq(j,i)   = W0
        ErosPot(j) = W0
        Couche(j)  =  0

        !Recherche de la premiere couche non vide MS2018
        Do k = 1, NbCouche
           If ((ProfilCourlis(i)%Z(k,j)-ProfilCourlis(i)%Z(k+1,j)) > EPS5) Then
              Couche(j) = k
              goto 10
           Endif
        Enddo
10      continue
        Xj(j) = ProfilCourlis(i)%X(j)
     Enddo

     ! Friction stress computation
     ! ------------------------------------

    ! Effectif friction stress for non-cohesive sediment
    V2 = V*V ! Velocity squared
    if (tauE_froude_scheme) then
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

      Rh = downwind_weight * max((SurfMouil(i)/PerimMouil(i) + SurfMouil(i+1)/PerimMouil(i+1) )/W2, EPS8) &
        + centered_weight * max( (SurfMouil(i)/PerimMouil(i) + SurfMouil(i-1)/PerimMouil(i-1) )/W2, EPS8)
      Rh13 = Rh**(1._DOUBLE/3._DOUBLE)
      TaE = Rho * Gpes * Rh * ( downwind_weight * ( FrottFlux(i) + FrottFlux(i+1) )/W2 + &
                                centered_weight * ( FrottFlux(i-1) + FrottFlux(i) )/W2 )

    else
      ! Old unstable version: stress computation using Kt from the first layer and section average velocity
      Kt  = CoucheSed(Couche(LimiteDepotG(i)))%Kt
      TaE = Rho * Gpes * V2 / (Kt * Kt * Rh13)
    end if

     Do j = LimiteDepotG(i), LimiteDepotD(i)

        k = Couche(j)
        If (k /= 0) Then
           Kp  = CoucheSed(k)%Kp
           Kt  = CoucheSed(k)%Kt
           d50 = CoucheSed(k)%D50
        Else
           Kp  = CoucheSed(1)%Kp
           Kt  = CoucheSed(2)%Kt
           d50 = CoucheSed(2)%D50
        Endif

        !---COHESIVE SEDIMENT
        ! Hydraulic friction stress
        H = max(W0, Zsl - ProfilCourlis(i)%Z(1,j))
        if(tau_option) then
          ! ML: le traitement implicite du depot de sable necessite une Ce constant
          ! sur la section, donc une contrainte TaH constante
          TaH = Rho * Gpes  * V2 / (Kp*Kp * Rh13)
        else
          TaH = Rho * Gpes * H * V2 / (Kp*Kp * Rh43)
        endif
        ! Hydraulic friction stress for section/maximum/average
        TauH(j,i) = TaH
        if (TaH > TauHMa) TauHMa = TaH
        TauHMo = TauHMo + TaH

        !---NON-COHESIVE SEDIMENT
        ! Flux (Engelund-Hansen)
        if (d50.GT.0.0 .and. TaE > EPS8) then
          Qv  = 0.05_DOUBLE * sqrt(d50 / Gpes / 1.6_DOUBLE) * &
                Kt * Kt * Rh13 / (Rho*Gpes) * &
                (TaE**W52) / (((RhoS-Rho) * Gpes * d50)**W32)
        else
          Qv  = 0.0
        end if
        ! Equilibrium concentration
        if (ABS(Sm * V) .LT. EPS8) then
          Ce = 0.0
        else
          Ce = RhoS * Qv * (Xj(LimiteDepotD(i))-Xj(LimiteDepotG(i))) / (Sm*V)
        end if

        Ceq(j,i) = Ce
        CeqMo = CeqMo + Ce
        ! Effective friction stress for section/maximum/average
        TauE(j,i) = TaE
        if (TaE > TauEMa) TauEMa = TaE
        TauEMo = TauEMo + TaE

        ! fin boucle sur les points du profil - calcul des contraintes
     Enddo

     TauHMax(i) = TauHMa
     ! MS2020: a changer si developpement
     TauHMoy(i) = TauHMo / dble(LimiteDepotD(i)-LimiteDepotG(i)+1)
     ! Fin MS2020

     TauEMax(i) = TauEMa
     TauEMoy(i) = TauEMo / dble(LimiteDepotD(i)-LimiteDepotG(i)+1)
     CeqMoy(i)  = CeqMo  / dble(LimiteDepotD(i)-LimiteDepotG(i)+1)

     ! Deposit processing
     ! -------------------
     if (implicit_deposit) then
        ! Cas des sables
        if (non_cohesive_sed) then
           ! 1- calcul de dx seulement sur les mailles où le depot a lieu
           dx(:) = W0 ! init
           lds   = W0 ! init
           CeqMo = W0 ! init

           Do j = LimiteDepotG(i), LimiteDepotD(i)
              If (Cs > Ceq(j,i)) Then
                 If (j == 1) Then
                    dxj = (Xj(2) - Xj(1)) / W2
                 Else If (j == NPt) Then
                    dxj = (Xj(NPt) - Xj(NPt-1)) / W2
                 Else
                    dxj = (Xj(j+1) - Xj(j-1)) / W2
                 Endif

                 dx(j) = dxj
                 lds   = lds + dxj
                 CeqMo = CeqMo + dxj*Ceq(j,i)

              End If
           End Do

           Cf = CoucheSed(2)%Cfond
           W  = CoucheSed(2)%Wc

           If (lds > W0) Then
              ! 2- implicitation du depot de
              CeqMo = CeqMo / lds ! concentration critique en moyenne
              ! schema implicite
              CSable(i) = ( Sm*Cs + Dt*W*lds*CeqMo ) / ( Sm + Dt*W*lds )

              ! 3- calcul du flux de depot sur les points du profil
              Cs = CSable(i) ! mise à jour de Cs après implicitation
              Do j = LimiteDepotG(i), LimiteDepotD(i)
                 dxj = dx(j) ! restaurer dxj
                 If (dxj > W0) Then ! depot sur ce point
                    Flux   = W * (Cs - Ceq(j,i))
                    Depo   = -Flux * dxj
                    VolDep = -Depo * Dt / Cf
                    HDepo  = VolDep / dxj

                    ProfilCourlis(i)%Z(2,j) = ProfilCourlis(i)%Z(2,j) + HDepo
                    ProfilCourlis(i)%Z(1,j) = ProfilCourlis(i)%Z(1,j) + HDepo
                    DeltaH(j,i) = DeltaH(j,i) + HDepo
                    ! NON: QSableCouche(2,i) = QSableCouche(2,i) + Depo
                 Endif
                 ! fin boucle cas des sables
              Enddo
           End If
        Endif

        ! Cas des vases
        ! 1- calcul de dx seulement sur les mailles où le depot a lieu
        dx(:) = W0 ! init
        ldv   = W0 ! init
        Do j = LimiteDepotG(i), LimiteDepotD(i)
           If (TauH(j,i) <= Tcd) Then

              If (j == 1) Then
                 dxj = (Xj(2) - Xj(1)) / W2
              Else If (j == NPt) Then
                 dxj = (Xj(NPt) - Xj(NPt-1)) / W2
              Else
                 dxj = (Xj(j+1) - Xj(j-1)) / W2
              Endif

              dx(j) = dxj
              ldv   = ldv + dxj*(W1 - (TauH(j,i) / Tcd))

           End If
        End Do

        Cf = CoucheSed(1)%Cfond
        W  = CoucheSed(1)%Wc

        If (ldv > W0) Then
           ! 2- implicitation du depot de vases
           CVase(i) = Sm*Cv / (Sm + Dt*W*ldv) ! schema implicite

           ! 3- calcul du flux de depot sur les points du profil
           Cv = CVase(i) ! mise à jour de Cv après implicitation
           Do j = LimiteDepotG(i), LimiteDepotD(i)
              dxj = dx(j) ! restaurer dxj
              If (dxj > W0) Then ! depot sur ce point
                 Flux   = W * Cv * (W1 - (TauH(j,i) / Tcd))
                 Depo   = -Flux * dxj
                 VolDep = -Depo * Dt / Cf
                 HDepo  = VolDep / dxj

                 ProfilCourlis(i)%Z(1,j) = ProfilCourlis(i)%Z(1,j) + HDepo
                 DeltaH(j,i) = DeltaH(j,i) + HDepo
                 ! NON: QVaseCouche(1,i) = QVaseCouche(1,i) + Depo
              End If
              ! Fin boucle - cas des vases
           Enddo
        End If

     ELSE ! schema explicite

        ! Cas des sables
        if (non_cohesive_sed) then
           Do j = LimiteDepotG(i), LimiteDepotD(i)
              Depo  = W0 !chb
              HDepo = W0 !chb
              If (Cs > Ceq(j,i)) Then
                 If (j == 1) Then
                    dxj = (Xj(2) - Xj(1)) / W2
                 Else If (j == NPt) Then
                    dxj = (Xj(NPt) - Xj(NPt-1)) / W2
                 Else
                    dxj = (Xj(j+1) - Xj(j-1)) / W2
                 Endif

                 Cf = CoucheSed(2)%Cfond
                 W  = CoucheSed(2)%Wc

                 Flux   = W * (Cs - Ceq(j,i))
                 Depo   = -Flux * dxj
                 VolDep = -Depo * Dt / Cf
                 HDepo  = VolDep / dxj

                 ProfilCourlis(i)%Z(2,j) = ProfilCourlis(i)%Z(2,j) + HDepo
                 ProfilCourlis(i)%Z(1,j) = ProfilCourlis(i)%Z(1,j) + HDepo
                 DeltaH(j,i) = DeltaH(j,i) + HDepo
                 QSableCouche(2,i) = QSableCouche(2,i) + Depo

              Endif
              ! fin boucle cas des sables
           Enddo
        Endif

        ! Cas des vases
        Do j = LimiteDepotG(i), LimiteDepotD(i)

           Depo  = W0 !chb
           HDepo = W0 !chb

           If (TauH(j,i) <= Tcd) Then

              If (j == 1) Then
                 dxj = (Xj(2) - Xj(1)) / W2
              Else If (j == NPt) Then
                 dxj = (Xj(NPt) - Xj(NPt-1)) / W2
              Else
                 dxj = (Xj(j+1) - Xj(j-1)) / W2
              Endif

              Cf = CoucheSed(1)%Cfond
              W  = CoucheSed(1)%Wc

              Flux   = W * Cv * (W1 - (TauH(j,i) / Tcd))
              Depo   = - max(W0, Flux * dxj)
              VolDep = -Depo * Dt / Cf
              HDepo  = VolDep / dxj

              ProfilCourlis(i)%Z(1,j) = ProfilCourlis(i)%Z(1,j) + HDepo
              DeltaH(j,i) = DeltaH(j,i) + HDepo
              QVaseCouche(1,i) = QVaseCouche(1,i) + Depo

           Endif
           ! Fin boucle - cas des vases
        Enddo
     END IF

     ! Traitement de l'erosion - determination de l'erosion potentielle
     ! ----------------------------------------------------------------
     Do j = LimiteDepotG(i), LimiteDepotD(i)

        If (j == 1) Then
           dxj = (Xj(2) - Xj(1)) / W2
        Else If (j == NPt) Then
           dxj = (Xj(NPt) - Xj(NPt-1)) / W2
        Else
           dxj = (Xj(j+1) - Xj(j-1)) / W2
        Endif

        k      = Couche(j)
        Vaseux = .true.
        If (k /= 0 ) Then
           If (CoucheSed(k)%Psable > LimiteSable) Vaseux = .false.
        Endif

        If (Vaseux) Then ! Erosion des vases
           If (k /= 0 ) Then
              Tce = CoucheSed(k)%TauCE
              M   = CoucheSed(k)%Mpart

           Else

              !If ((j > 1 ) .and. (Couche(j-1) /= 0)) Then ! ML bug quand j=1
              !   Tce = CoucheSed(Couche(j-1))%TauCE
              !   M   = CoucheSed(Couche(j-1))%Mpart
              !Else If ((j < NPt) .and. (Couche(j+1) /= 0)) Then ! bug quand j=NPt
              !   Tce = CoucheSed(Couche(j+1))%TauCE
              !   M   = CoucheSed(Couche(j+1))%Mpart
              ! ML
              If (j > 1 .and. j < NPt) Then
                 If (Couche(j-1) /= 0) Then
                    Tce = CoucheSed(Couche(j-1))%TauCE
                    M   = CoucheSed(Couche(j-1))%Mpart
                 Else If (Couche(j+1) /= 0) Then
                    Tce = CoucheSed(Couche(j+1))%TauCE
                    M   = CoucheSed(Couche(j+1))%Mpart
                 Else
                    Tce = 1.e+6_DOUBLE
                    M   = W0
                 End If

              Else
                 Tce = 1.e+6_DOUBLE
                 M   = W0
              Endif

           Endif

           If (TauH(j,i) >= Tce) Then
              Flux = M * (TauH(j,i) / Tce - W1)
              ErosPot(j) =  Flux * dxj
           Endif

        Else ! Erosion des sables
           If (non_cohesive_sed) then ! ML
           W = CoucheSed(k)%Wc

           If (Cs < Ceq(j,i)) Then
              Flux = W * (Ceq(j,i) - Cs)
              ErosPot(j) = Flux * dxj
           Endif
           Endif ! ML
        Endif
        ! fin boucle sur les points du profil - erosion potentielle
     Enddo

     ! Traitement de l'erosion - calcul de l'erosion reelle
     ! ----------------------------------------------------
     Do j = LimiteDepotG(i), LimiteDepotD(i)

        Eros  = W0 !chb
        VolPot = W0 !chb
        HEros  = W0 !chb

        k = Couche(j)

        If (k /= 0) Then

           If (j == 1) Then
              dxj  = (Xj(2) - Xj(1)) / W2
              Eros = W23 * ErosPot(1)   + W13 * ErosPot(2)
           Else If (j == NPt) Then
              dxj  = (Xj(NPt) - Xj(NPt-1)) / W2
              Eros = W23 * ErosPot(NPt) + W13 * ErosPot(NPt-1)
           Else
              dxj  = (Xj(j+1) - Xj(j-1)) / W2
              Eros = W12 * ErosPot(j)   + W14 * (ErosPot(j-1) + ErosPot(j+1))
           Endif

           Cf = CoucheSed(k)%Cfond
           Ps = CoucheSed(k)%Psable

           VolPot = Eros / Cf * Dt
           VolDis = (ProfilCourlis(i)%Z(k,j) - ProfilCourlis(i)%Z(k+1,j)) * dxj

           If (VolPot > VolDis)   VolPot = VolDis ! l'erosion est limitee par l'epaisseur de la couche

           HEros = VolPot / dxj
           QVaseCouche(k,i)  = QVaseCouche(k,i)  + VolPot * Cf * &
                (W1 - Ps / 100._DOUBLE) / Dt
           QSableCouche(k,i) = QSableCouche(k,i) + VolPot * Cf * &
                (Ps / 100._DOUBLE) / Dt

           Do kk = 1,k
              ProfilCourlis(i)%Z(kk,j) = ProfilCourlis(i)%Z(kk,j) - HEros
           Enddo

           DeltaH(j,i) = DeltaH(j,i) - HEros

        Endif
        !fin boucle sur les points du profil - calcul erosion reelle
     Enddo

     ! Mise a jour des points bas des interfaces sedimentaires
     Do k = 1, NbCouche+1
        z_ref = INFINI
        Do j = 1,NPt
           z_ref = min(z_ref,ProfilCourlis(i)%Z(k,j))
        End do
        ProfilCourlis(i)%Zref(k) = z_ref
     Enddo

     ! Deallocation de memoire des tableaux locaux
     ! -------------------------------------------
     deallocate (Xj, dx, Couche, ErosPot)
     ! fin boucle sur les profils
  Enddo

  !=========================================================================
  !  Erreur%arbredappel = arbredappel_old

  return

End Subroutine Sedimento
