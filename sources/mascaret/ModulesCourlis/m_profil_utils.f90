MODULE M_PROFIL_UTILS
  USE M_PRECISION, ONLY: &
       DOUBLE, SIMPLE 
  USE M_PARAMETRE_C, ONLY: &
       EPS1, EPS2, EPS10, INFINI, &  ! precision
       W0, W09, W12, & ! fraction
       GPES, PI        ! physical constant   
  USE M_CONSTANTES_CALCUL_C, ONLY: &
       NOYAU_SARAP, NOYAU_REZODT, NOYAU_MASCARET
  USE M_PROFIL_T, ONLY: &
       PROFIL_T
  USE M_PROFIL_PLAN_T, ONLY: &
       PROFIL_PLAN_T
  USE M_PROFIL_COURLIS_T, ONLY: &
       PROFIL_COURLIS_T
  !------------------------------
  IMPLICIT NONE
  !------------------------------
  ! FOR DIFFERENT TYPE OF EVOLUTION OF THE PROFILES BY BEDLOAD
  TYPE ARRAY_POINTER_T
     INTEGER :: DIM1, DIM2 ! dimensions
     INTEGER, POINTER :: I(:,:) => NULL() ! integer data
     REAL(DOUBLE), POINTER :: R(:,:) => NULL() ! real data
  END TYPE ARRAY_POINTER_T
  !------------------------
  REAL(DOUBLE), PARAMETER :: &
       ZERO = EPS10, & ! define zero
       CFPL = EPS1 ! W12     ! 0.5*PAS: thresold for planim
  INTEGER, PARAMETER :: & ! type of profil evolution
       PROF_EVOL_UNIF = 1, &  ! flat deposit - uniform erosion
       PROF_EVOL_SIMP = 2, &  ! uniform deposit and erosion
       PROF_EVOL_EQUI = 3     ! based on the theory of stable river
  INTEGER :: NPROF = 0, NPAS = 0 ! to be initialized by PROFIL_EVOLUTION
  INTEGER, POINTER :: CPT_PLANIM(:) => NULL() ! compter of planim
CONTAINS
  !------------------------------------
  SUBROUTINE GET_FREE_UNIT(UI)
    INTEGER, INTENT(OUT) :: UI
    LOGICAL :: PRESENT
    DO UI = 10, 99 ! find a free lecture unit
       INQUIRE(UNIT = UI, OPENED = PRESENT)
       IF(.NOT.PRESENT) RETURN
    END DO
  END SUBROUTINE GET_FREE_UNIT
  !------------------------------------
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
  !------------------------------------
  SUBROUTINE ALLOC_ARRAY_POINTER(AP, &
       DIM1, DIM2, IDATA, RDATA)
    TYPE(ARRAY_POINTER_T), INTENT(INOUT) :: AP
    INTEGER, INTENT(IN) :: DIM1
    INTEGER, INTENT(IN), OPTIONAL :: DIM2
    LOGICAL, INTENT(IN), OPTIONAL :: IDATA, RDATA
    AP%DIM1 = DIM1
    IF(PRESENT(DIM2)) THEN
       AP%DIM2 = DIM2
    ELSE ! defaut DIM2
       AP%DIM2 = 1
    END IF
    IF(PRESENT(IDATA)) THEN
       IF(IDATA) ALLOCATE(AP%I(AP%DIM1, AP%DIM2))
    END IF
    IF(PRESENT(RDATA)) THEN
       IF(RDATA) ALLOCATE(AP%R(AP%DIM1, AP%DIM2))
    END IF
  END SUBROUTINE ALLOC_ARRAY_POINTER
  !------------------------------------
  SUBROUTINE FREE_ARRAY_POINTER(AP)
    TYPE(ARRAY_POINTER_T), INTENT(INOUT) :: AP
    IF(ASSOCIATED(AP%I)) DEALLOCATE(AP%I)
    IF(ASSOCIATED(AP%R)) DEALLOCATE(AP%R)
  END SUBROUTINE FREE_ARRAY_POINTER
  !------------------------------------
  FUNCTION INTERPROFIL(VARPROFIL, TIRANT, PAS) RESULT(VAR)
    REAL(DOUBLE), INTENT(IN) :: VARPROFIL(:), TIRANT, PAS
    REAL(DOUBLE) :: VAR, YPAS, YDT
    INTEGER :: IPAS
    YPAS = TIRANT / PAS
    IPAS = INT(YPAS) + 1
    IF(IPAS <= 0) STOP "ERROR INTERPROFIL: IPAS <= 0"
    IF(IPAS >= NPAS) IPAS = NPAS - 1 ! redefine IPAS for prolongating
    YDT = YPAS - (IPAS - 1)
    VAR = VARPROFIL(IPAS) + YDT*(VARPROFIL(IPAS+1) - VARPROFIL(IPAS))
  END FUNCTION INTERPROFIL
  !------------------------------------
END MODULE M_PROFIL_UTILS
