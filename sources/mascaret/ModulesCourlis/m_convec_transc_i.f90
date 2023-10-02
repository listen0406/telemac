module M_CONVEC_TRANSC_I
  !***********************************************************************

  interface

     subroutine Convec_Transc ( &
                                ! Donnees Initiales et Resultat
          T2 , & ! Grandeur (AC) apres convection
          T1 , & ! Grandeur (AC) donnee a t
                                ! Donnees hydrauliques
          U ,  & ! Vitesse a t+dt
          Q ,  & ! Flux de masse aux interfaces donné par Mascaret
                                ! Donnees TRACER
          Conc , &   ! Concentration en suspension a t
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
       use M_MESSAGE_C
       use M_TRAITER_ERREUR_I
  
       implicit none

       ! Variables Globales
       ! ------------------
       !.. Donnees Initiales et Resultats
       real (DOUBLE), dimension(:)             , intent(out) :: T2
       real (DOUBLE), dimension(:)             , intent(in) :: T1
       !.. Donnees hydrauliques
       real (DOUBLE), dimension(:)             , intent(in) :: U
       real (DOUBLE), dimension(:)             , intent(in) :: Q
       !.. Donnees TRACER
       real (DOUBLE), dimension(:)             , intent(in) :: Conc 
       real (DOUBLE)                           , intent(in) :: CLAM
       real (DOUBLE)                           , intent(in) :: CLAV
       !.. Modele
       real (DOUBLE)                           , intent(in   ) :: DT
       real (DOUBLE), dimension(:)             , intent(in   ) :: X
       type (ERREUR_T)                         , intent(inout) :: Erreur

     end subroutine Convec_Transc

  end interface

end module M_CONVEC_TRANSC_I
