subroutine Convec_Transc ( &
                                ! Donnees Initiales et Resultat
     T2 , & ! Grandeur convecté a t+1
     Conc , & ! Concentration en suspension a t
                                ! Donnees hydrauliques
     Sm0, & ! Surface mouillée à t
     Sm1, & ! Surface mouillée à t+1
     U ,  & ! Vitesse a t+dt
     Q ,  & ! Flux de masse aux interfaces donné par Mascaret
                                ! Donnees TRACER
     CLAM , &   ! Condition Limite Amont
     CLAV , &   ! Condition Limite Aval
                                ! Modele
     X , & ! Abscisse des concentrations
     DT , & ! Pas de temps
     Erreur )

  !*****************************************************************************
  use M_PRECISION
  use M_PARAMETRE_C

  use M_ERREUR_T
  use M_MESSAGE_C           ! Messages d'erreur
  use M_TRAITER_ERREUR_I

  use M_BISSDL_I

  implicit none

  ! Variables Globales
  ! ------------------
  !.. Donnees Initiales et Resultats
  real (DOUBLE), dimension(:)             , intent(out)   :: T2
  real (DOUBLE), dimension(:)             , intent(inout) :: Conc 
  !.. Donnees hydrauliques
  real (DOUBLE), dimension(:)             , intent(in) :: Sm0
  real (DOUBLE), dimension(:)             , intent(in) :: Sm1
  real (DOUBLE), dimension(:)             , intent(in) :: U
  real (DOUBLE), dimension(:)             , intent(in) :: Q
  !.. Donnees TRACER
  real (DOUBLE)                           , intent(in) :: CLAM
  real (DOUBLE)                           , intent(in) :: CLAV
  !.. Modele
  real (DOUBLE)                           , intent(in   ) :: DT
  real (DOUBLE), dimension(:)             , intent(in   ) :: X
  type (ERREUR_T)                         , intent(inout) :: Erreur

  ! Variables Locales
  ! -----------------
  ! Variables locales
  integer :: NbProf  ! Nombre de sections de calcul
  integer :: i        ! compteur
  integer :: retour ! Code de retour de la fonction read, allocate
  real(DOUBLE), dimension(:), allocatable :: XI      ! Abscisses des interfaces
  real(DOUBLE), dimension(:), allocatable :: DX      ! Taille des mailles VF
  real(DOUBLE), dimension(:), allocatable :: XD      ! centre des mailles VF (maillage décalé)
  ! schéma
  !logical, parameter :: schema_implicite = .false.
  logical, parameter :: schema_implicite = .true.
  ! implicite
  real(DOUBLE), parameter :: theta = 1.D0
  real(DOUBLE), parameter :: W1_theta = W1 - theta ! 1 - theta
  real(DOUBLE) :: DTDX, QLP, QLM, QRP, QRM, AN, BN, CN
  real(DOUBLE), dimension(:), allocatable :: A, B, C, D         ! coefficients de la matrice
  ! explicite
  real(DOUBLE), dimension(:), allocatable :: CL , CR   ! concentration aux interfaces
  real(DOUBLE), dimension(:), allocatable :: Flux    ! Flux aux interfaces
  real(DOUBLE)  :: pente_amont, pente_aval, pente, CFL

  ! Initialisations
  ! ---------------
  NbProf=size(X)

  Allocate(XI(NbProf), STAT=retour)
  If (retour /= 0) Then
     Erreur%Numero = 5
     Erreur%ft   = err_5
     Erreur%ft_c = err_5c
     call TRAITER_ERREUR (Erreur, 'XI')
     return
  End if
  XI(:) = W0

  Allocate(DX(NbProf), STAT=retour)
  If (retour /= 0) Then
     Erreur%Numero = 5
     Erreur%ft   = err_5
     Erreur%ft_c = err_5c
     call TRAITER_ERREUR (Erreur, 'DX')
     return
  End if
  DX(:) = W0

  Allocate(XD(NbProf), STAT=retour)
  If (retour /= 0) Then
     Erreur%Numero = 5
     Erreur%ft   = err_5
     Erreur%ft_c = err_5c
     call TRAITER_ERREUR (Erreur, 'XD')
     return
  End if
  XD(:) = W0

  !.. Maillages: Nx = NbProf
  ! Profils:  X(1)------|------X(2)-----|-----X(NX-1)-----|----------X(NX)
  ! interface         XI(1)-----------XI(2)-------------XI(NX-1)----------------XI(NX)
  !           XD(1) -----------XD(2)----------D(NX-1)----------------XD(N)
  ! Remarque: en général, X(i) n'est pas XD(i)

  ! première maille, pas besoin de définir XI(0)
  XI(1)  = ( X(2)  + X(1) ) / W2
  XD(1)  =   X(1)
  DX(1)  = ( XI(1) - XD(1) ) * W2

  ! mailles internes
  do i = 2 , NbProf - 1
     XI(i) = ( X(i)  + X(i+1) )  / W2
     XD(i) = ( XI(i) + XI(i-1) ) / W2
     DX(i) =   XI(i) - XI(i-1)
  end do

  ! dernière maille, pas besoin de définir XI(NX)
  XD(NbProf) = X(NbProf)
  DX(NbProf) = (XD(NbProf) - XI(NbProf-1)) * W2

  ! schéma implicite
  if (schema_implicite) then

     Allocate(A(NbProf),STAT=retour)
     If (retour /= 0) Then
        Erreur%Numero = 5
        Erreur%ft   = err_5
        Erreur%ft_c = err_5c
        call TRAITER_ERREUR (Erreur, 'A')
        return
     End if

     Allocate(B(NbProf),STAT=retour)
     If (retour /= 0) Then
        Erreur%Numero = 5
        Erreur%ft   = err_5
        Erreur%ft_c = err_5c
        call TRAITER_ERREUR (Erreur, 'B')
        return
     End if

     Allocate(C(NbProf),STAT=retour)
     If (retour /= 0) Then
        Erreur%Numero = 5
        Erreur%ft   = err_5
        Erreur%ft_c = err_5c
        call TRAITER_ERREUR (Erreur, 'C')
        return
     End if

     Allocate(D(NbProf),STAT=retour)
     If (retour /= 0) Then
        Erreur%Numero = 5
        Erreur%ft   = err_5
        Erreur%ft_c = err_5c
        call TRAITER_ERREUR (Erreur, 'D')
        return
     End if

     ! assemblage de la matrice tri-diagonale
     ! condition limites amont C_1 = CLAM
     A(1) = W0
     B(1) = W1
     C(1) = W0
     D(1) = CLAM

     ! condition limites aval 
     If (Q(NbProf) > W0) Then ! C_N = C_N-1
        A(NbProf) = -W1
        B(NbProf) =  W1
        C(NbProf) =  W0
        D(NbProf) =  W0
     Else ! C_N = CLAV
        A(NbProf) =  W0
        B(NbProf) =  W1
        C(NbProf) =  W0
        D(NbProf) =  CLAV
     Endif

     ! mailles internes
     do i = 2 , NbProf - 1

        ! DT/DX
        DTDX = DT/DX(i)
        ! Q_i-1/2
        QLP = max(W0, Q(i-1))
        QLM = Q(i-1) - QLP
        ! Q_i+1/2
        QRP = max(W0, Q(i))
        QRM = Q(i) - QRP
        ! (A,B,C)_i^n+1
        A(i) = -theta * DTDX * QLP
        B(i) =  Sm1(i) + theta * DTDX * ( QRP - QLM )
        C(i) =  theta * DTDX * QRM
        ! (A,B,C)_i^n
        AN =  W1_theta * DTDX * QLP
        BN =  Sm0(i) - W1_theta * DTDX * ( QRP - QLM )
        CN = -W1_theta * DTDX * QRM
        ! D
        D(i) = AN*Conc(i-1) + BN*Conc(i) + CN*Conc(i+1)

     end do

     ! Resolution du systeme tri-diagonal
     call Bissdl  (  &
          T2     ,  & ! Solution C_n+1
          A      ,  & ! ! Coefficient
          B      ,  & ! ! de la
          C      ,  & ! ! matrice de
          D      ,  & ! ! diffusion
          NbProf ,  & ! Nombre de point des tableaux
          Erreur   )

     ! on retourne T2 sous la forme conservative
     do i = 1 , NbProf
        T2(i) = T2(i) * Sm1(i)
     end do

     Deallocate(XI, XD, DX, A, B, C, D)

     return

  end if

  ! schéma explicite
  Allocate(CL(NbProf), STAT=retour)
  If (retour /= 0) Then
     Erreur%Numero = 5
     Erreur%ft   = err_5
     Erreur%ft_c = err_5c
     call TRAITER_ERREUR (Erreur, 'CL')
     return
  End if
  CL(:) = W0

  Allocate(CR(NbProf), STAT=retour)
  If (retour /= 0) Then
     Erreur%Numero = 5
     Erreur%ft   = err_5
     Erreur%ft_c = err_5c
     call TRAITER_ERREUR (Erreur, 'CR')
     return
  End if
  CR(:) = W0

  Allocate(Flux(0 : NbProf), STAT=retour)
  If (retour /= 0) Then
     Erreur%Numero = 5
     Erreur%ft   = err_5
     Erreur%ft_c = err_5c
     call TRAITER_ERREUR (Erreur, 'Flux')
     return
  End if
  Flux(:) = W0

  !.. Critere de CFL sur les mailles
  do i = 1 , NbProf
     CFL = U(i) * DT / DX(i)
     if( CFL.GT.1.d0 ) then
        print*, 'Problem with the Courant–Friedrichs–Lewy condition : '
        print*, '=================================================='
        print*, 'Index : ',i,' Abscissa : ', X(i)
        print*, 'Cell size              : ', DX(i)
        print*, 'Speed                  : ', U(i)
        print*, 'Time step              : ', DT
        print*, 'Courant number         : ', CFL
        exit
     end if
  end do

  ! Calcul des pentes
  ! --------------------

  ! première maille
  pente_amont = (Conc(1) - CLAM ) / DX(1)
  pente_aval  = (Conc(2) - Conc(1)) / DX(1)
  pente       = minmod (pente_amont, pente_aval)
  CL(1) = Conc(1) - pente * DX(1) / W2
  CR(1) = Conc(1) + pente * DX(1) / W2

  ! mailles internes
  do i = 2 , NbProf - 1
     pente_amont = ( Conc(i)   - Conc(i-1) ) / ( XD(i  ) - XD(i-1) )
     pente_aval  = ( Conc(i+1) - Conc(i)   ) / ( XD(i+1) - XD(i  ) )
     pente       = minmod (pente_amont, pente_aval)
     CL(i) = Conc(i) + pente * ( XI(i-1) - XD(i) )
     CR(i) = Conc(i) + pente * ( XI(i)   - XD(i) )
  enddo

  ! dernière maille
  If (Q(NbProf) > W0) Then
     pente = W0 ! neumann, pente nulle
  Else
     pente_amont = (Conc(NbProf) - Conc(NbProf - 1)) / DX(NbProf)
     pente_aval  = (CLAV         - Conc(NbProf))     / DX(NbProf)
     pente       = minmod (pente_amont, pente_aval)
  End If
  CL(NbProf) = Conc(NbProf) - pente * DX(NbProf) / W2 
  CR(NbProf) = Conc(NbProf) + pente * DX(NbProf) / W2 

  ! Calcul des flux aux interfaces (i+1/2) par le schéma de Godunov
  ! --------------------------------------------------------------------
  Flux(0) = MAX (W0, Q(1)) * CLAM + MIN (W0, Q(1)) * CL(1)
  do i = 1 , NbProf - 1                       ! Nb  interfaces "internes" au bief
     Flux(i) = MAX (W0, Q(i)) * CR(i) + MIN (W0, Q(i)) * CL(i+1)
  enddo
  Flux(NbProf) = MAX (W0, Q(NbProf)) * CR(NbProf) + MIN (W0, Q(NbProf)) * CLAV

  ! Mise à jour la grandeur convectée
  do i = 1 , NbProf
     ! T2- = A*C (conservative)
     T2(i) =  Sm0(i) * Conc(i) - DT * ( Flux(i) - Flux(i-1) ) / DX(i)
  enddo

  ! 
  Deallocate(XI, XD, DX, CL, CR, Flux)

  return

  !---------------------------------------------------------------------
contains
  !---------------------------------------------------------------------
  function minmod (pente_amont, pente_aval) result (pente)
    real (DOUBLE), intent(in) :: pente_amont, pente_aval
    real (DOUBLE) :: pente
    !
    pente = W0
    If (pente_amont > W0 .and. pente_aval > W0) Then
       pente = MIN(pente_amont, pente_aval)
    Else If (pente_amont < W0 .and. pente_aval < W0) Then
       pente = MAX(pente_amont, pente_aval)
    End If
  end function minmod
  !---------------------------------------------------------------------
end subroutine Convec_Transc
