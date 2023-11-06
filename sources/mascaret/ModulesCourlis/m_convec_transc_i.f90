module M_CONVEC_TRANSC_I
  !***********************************************************************

  interface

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
       
     end subroutine Convec_Transc

  end interface

end module M_CONVEC_TRANSC_I
