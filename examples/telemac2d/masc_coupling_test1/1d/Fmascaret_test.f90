program call_subroutine
   ! use M_MODELE_MASCARET_T   ! Type MODELE_MASCARET_T
   ! use M_ETAT_MASCARET_T     ! Type ETAT_MASCARET_T
   ! use M_APIMASCARET_STATIC

   implicit none

   integer  :: Erreur                  ! different de 0 si erreur
   integer  :: Identifiant             ! Identifiant de l'instance Mascaret utilise en argument des autres fonctions de l'API
   character(LEN=255), allocatable  :: TabNomFichier(:)  ! Tableau des noms des fichiers natifs Mascaret a importer
   character(LEN=40),  allocatable  :: TypeNomFichier(:) ! Tableau des type des fichiers natifs Mascaret a importer:
                                                                  ! "dico", "casier", "geo", "loi", "cas","listing","damocle",
                                                                  ! "res", "listing_casier", "listing_liaison", "res_casier", "res_liaison"
   integer                         :: Taille         ! Taille des 2 tableaux TabNomFichier et TypeNomFichier
   integer                         :: Impression     ! impression sur les fichiers listing (1-> Vrai 0-> Faux)
   character(LEN=40)               :: nameVar
   character(LEN=255)              :: FichierMascaret, LigFile
   real(8) :: Tinit, deltaT, modelX, PreviousTime
   integer :: taille1, taille2, taille3, TimeStepNum, SimulPhase

   ! type(MODELE_MASCARET_T)  :: Modele
   ! type(ETAT_MASCARET_T)    :: Etat


   ! allocate(TabNomFichier(8))
   ! allocate(TypeNomFichier(8))

   Impression = 1
   Erreur = 0
   ! Taille = 8

   FichierMascaret  = 'mascaret0.txt'

   ! TabNomFichier(1) = 'mascaret0.xcas'
   ! TabNomFichier(2) = 'mascaret0.geo'
   ! TabNomFichier(3) = 'inflow_Q(t).loi'
   ! TabNomFichier(4) = 'outlet_Z(t).loi'
   ! TabNomFichier(5) = 'mascaret0.lig'
   ! TabNomFichier(6) = 'mascaret0.res'
   ! TabNomFichier(7) = 'stage.loi'
   ! TabNomFichier(8) = 'result.listing'

   ! TypeNomFichier(1) = 'xcas'
   ! TypeNomFichier(2) = 'geo'
   ! TypeNomFichier(3) = 'loi'
   ! TypeNomFichier(4) = 'loi'
   ! TypeNomFichier(5) = 'lig'
   ! TypeNomFichier(6) = 'res'
   ! TypeNomFichier(7) = 'loi'
   ! TypeNomFichier(8) = 'listing'
   write(*,*) "NO TypeNomFichier and TabNomFichier"

   write(*,*) 'begin'
   CALL CREATE_MASCARET(Erreur, Identifiant)
   write(*,*) 'created mascaret, Identifiant=', Identifiant
   write(*,*) '--------------------------------------------'

   CALL IMPORT_MODELE_MASCARET( &
      Erreur, &
      Identifiant, &
      TabNomFichier, &
      TypeNomFichier, &
      Taille, &
      Impression, &
      FichierMascaret &
   )
   write(*,*) 'import model mascaret, Identifiant=', Identifiant
   write(*,*) '--------------------------------------------'

   
   ! Modele = ptrTabMascaret(Identifiant)%ModeleMascaret
   ! Etat  = ptrTabMascaret(Identifiant)%EtatMascaret
   ! write(*,*) 'model.x direct from module', Modele%X(2)


   nameVar = 'Model.InitTime'
   CALL GET_DOUBLE_MASCARET(&
      Erreur, Identifiant, &
      nameVar, 0, 0, 0, &
      Tinit)
   write(*,*) 'get initTime', Tinit

   nameVar = 'Model.DT'
   CALL GET_DOUBLE_MASCARET(&
      Erreur, Identifiant, &
      nameVar, 0, 0, 0, &
      deltaT)
   write(*,*) 'get DT', deltaT

   nameVar = 'Model.X'
   CALL GET_TAILLE_VAR_MASCARET(&
      Erreur, Identifiant, &
      nameVar, 0, &
      taille1, taille2, taille3)
   write(*,*) 'get size of Model.X', taille1,taille2,taille3

   nameVar = 'Model.X'
   CALL GET_DOUBLE_MASCARET(&
      Erreur, Identifiant, &
      nameVar, 2, 0, 0, &
      modelX)
   write(*,*) 'get Model.X', modelX
   write(*,*) '--------------------------------------------'

   ! write(*,*) "lig file=",trim(TabNomFichier(5))
   LigFile = "mascaret0.lig"
   write(*,*) "Impression=",Impression
   CALL INIT_ETAT_MASCARET(Erreur, Identifiant, LigFile, Impression)
   write(*,*) 'init etat mascaret'
   write(*,*) '--------------------------------------------'


   nameVar = 'State.PreviousTime'
   CALL GET_DOUBLE_MASCARET(&
      Erreur, Identifiant, &
      nameVar, 0, 0, 0, &
      PreviousTime)
   write(*,*) 'get previous time', PreviousTime

   nameVar = 'State.TimeStepNum'
   CALL GET_INT_MASCARET(&
      Erreur, Identifiant, &
      nameVar, 0, 0, 0, &
      TimeStepNum)
   write(*,*) 'get TimeStepNum', TimeStepNum

   nameVar = 'State.SimulPhase'
   CALL GET_INT_MASCARET(&
      Erreur, Identifiant, &
      nameVar, 0, 0, 0, &
      SimulPhase)
   write(*,*) 'get SimulPhase', SimulPhase
   ! CALL CALCUL_MASCARET(Erreur, Identifiant, Tinit, Tinit, deltaT, Impression)
   CALL CALCUL_MASCARET(Erreur, Identifiant, Tinit, Tinit+deltaT, deltaT, Impression)
   nameVar = 'State.PreviousTime'
   CALL GET_DOUBLE_MASCARET(&
      Erreur, Identifiant, &
      nameVar, 0, 0, 0, &
      PreviousTime)
   write(*,*) 'get previous time', PreviousTime

   nameVar = 'State.TimeStepNum'
   CALL GET_INT_MASCARET(&
      Erreur, Identifiant, &
      nameVar, 0, 0, 0, &
      TimeStepNum)
   write(*,*) 'get TimeStepNum', TimeStepNum

   nameVar = 'State.SimulPhase'
   CALL GET_INT_MASCARET(&
      Erreur, Identifiant, &
      nameVar, 0, 0, 0, &
      SimulPhase)
   write(*,*) 'get SimulPhase', SimulPhase

   CALL CALCUL_MASCARET(Erreur, Identifiant, Tinit+deltaT, Tinit+2.*deltaT, deltaT, Impression)
   nameVar = 'State.PreviousTime'
   CALL GET_DOUBLE_MASCARET(&
      Erreur, Identifiant, &
      nameVar, 0, 0, 0, &
      PreviousTime)
   write(*,*) 'get previous time', PreviousTime

   nameVar = 'State.TimeStepNum'
   CALL GET_INT_MASCARET(&
      Erreur, Identifiant, &
      nameVar, 0, 0, 0, &
      TimeStepNum)
   write(*,*) 'get TimeStepNum', TimeStepNum

   nameVar = 'State.SimulPhase'
   CALL GET_INT_MASCARET(&
      Erreur, Identifiant, &
      nameVar, 0, 0, 0, &
      SimulPhase)
   write(*,*) 'get SimulPhase', SimulPhase

   CALL CALCUL_MASCARET(Erreur, Identifiant, Tinit+2.*deltaT, Tinit+3.*deltaT, deltaT, Impression)
   nameVar = 'State.PreviousTime'
   CALL GET_DOUBLE_MASCARET(&
      Erreur, Identifiant, &
      nameVar, 0, 0, 0, &
      PreviousTime)
   write(*,*) 'get previous time', PreviousTime

   nameVar = 'State.TimeStepNum'
   CALL GET_INT_MASCARET(&
      Erreur, Identifiant, &
      nameVar, 0, 0, 0, &
      TimeStepNum)
   write(*,*) 'get TimeStepNum', TimeStepNum

   nameVar = 'State.SimulPhase'
   CALL GET_INT_MASCARET(&
      Erreur, Identifiant, &
      nameVar, 0, 0, 0, &
      SimulPhase)
   write(*,*) 'get SimulPhase', SimulPhase


   write(*,*) 'calcul mascaret'
   write(*,*) '--------------------------------------------'

   CALL FREE_ALL_SAVE_ETAT_MASCARET(Erreur, Identifiant)
   write(*,*) 'free all etat mascaret'
   write(*,*) '--------------------------------------------'

   CALL DELETE_MASCARET(Erreur, Identifiant)
   write(*,*) 'delete mascaret'
   write(*,*) '--------------------------------------------'


   write(*, '(a)') ' '

   write(*, *) '---Simulation complete---'
   write(*, *) '---MASC program end---' 

end program call_subroutine
