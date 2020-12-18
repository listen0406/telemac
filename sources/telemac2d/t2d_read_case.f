      !~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      !BRIEF READS THE CASE FILE
      !~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      !
      !HISTORY Y AUDOUIN (EDF R&D, LNHE)
      !+       21/08/2013
      !+       V6P3
      !+       CREATION OF THE FILE
      !
      !~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      !PARAM INST   [IN,OUT]    THE INSTANCE
      !PARAM CAS_FILE   [IN]    PATH TO THE CASE FILE
      !PARAM DICO_FILE  [IN]    PATH TO THE DICTIONARY FILE
      !PARAM IERR      [OUT]    0 IF SUBROUTINE SUCCESSFULL,
      !+                        ERROR ID OTHERWISE
      !~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      SUBROUTINE t2d_READ_CASE(
     &  T2D_CAS, T2D_DICO,
     &  GAI_CAS, GAI_DICO,
     &  ICE_CAS, ICE_DICO,
     &  SIS_CAS, SIS_DICO,
     &  WAC_CAS, WAC_DICO,
     &  WAQ_CAS, WAQ_DICO,
     &  INIT, IERR)

        use declarations_special
        use interface_telemac2d, dummy_sub=> t2d_read_case
        use declarations_telemac, only : coupling
        use bief
        USE DECLARATIONS_WAQTEL,  ONLY : WAQ_FILES,MAXLU_WAQ
        USE DECLARATIONS_KHIONE,  ONLY : ICE_FILES,MAXLU_ICE
        USE DECLARATIONS_GAIA,    ONLY : GAI_FILES,MAXLU_GAI
        USE DECLARATIONS_SISYPHE, ONLY : SIS_FILES,MAXLU_SIS
        USE DECLARATIONS_TOMAWAC, ONLY : WAC_FILES,MAXLU_WAC
        USE INTERFACE_GAIA, only: lecdon_gaia
        USE INTERFACE_sisyphe, only: lecdon_sisyphe
        USE INTERFACE_waqtel, only: lecdon_waqtel
        USE INTERFACE_khione, only: lecdon_khione
        use couple_mod

        implicit none
!
        LOGICAL,            INTENT(IN) :: INIT
        INTEGER,            INTENT(OUT) :: IERR
        CHARACTER(LEN=250), INTENT(IN) :: T2D_CAS
        CHARACTER(LEN=250), INTENT(IN) :: T2D_DICO
        CHARACTER(LEN=250), INTENT(IN) :: GAI_CAS
        CHARACTER(LEN=250), INTENT(IN) :: GAI_DICO
        CHARACTER(LEN=250), INTENT(IN) :: SIS_CAS
        CHARACTER(LEN=250), INTENT(IN) :: SIS_DICO
        CHARACTER(LEN=250), INTENT(IN) :: ICE_CAS
        CHARACTER(LEN=250), INTENT(IN) :: ICE_DICO
        CHARACTER(LEN=250), INTENT(IN) :: WAC_CAS
        CHARACTER(LEN=250), INTENT(IN) :: WAC_DICO
        CHARACTER(LEN=250), INTENT(IN) :: WAQ_CAS
        CHARACTER(LEN=250), INTENT(IN) :: WAQ_DICO
!
!-----------------------------------------------------------------------
!
!
!-----------------------------------------------------------------------
!
        IERR = 0
!
!
!       INITIAL TIME FOR COMPUTATION DURATION
!
        CALL DATE_AND_TIME(VALUES=start_time)
!
!       Initating bief
!
        CALL BIEF_INIT(working_path,len_working_path,INIT)
!
!       PRINTS BANNER TO LISTING
!
        CALL PRINT_HEADER(CODE_TELEMAC2D,'                        ')
!
!-----------------------------------------------------------------------
!
!       READS THE STEERING FILE
        CALL LECDON_TELEMAC2D(T2D_CAS,T2D_DICO,
     &                        gai_cas,gai_dico,
     &                        ice_cas,ice_dico)
!
!-----------------------------------------------------------------------
!
        ! SISYPHE Coupling
        IF(INCLUS(COUPLING,'SISYPHE')) THEN
!
          CALL PRINT_HEADER(CODE_SISYPHE,CODE_TELEMAC2D)
!
          CALL LECDON_SISYPHE(CODE_TELEMAC2D,SIS_CAS,SIS_DICO)
        ENDIF
        ! GAIA coupling
        IF(INCLUS(COUPLING,'GAIA')) THEN
          CALL PRINT_HEADER(CODE_GAIA,CODE_TELEMAC2D)
!
          CALL LECDON_GAIA(CODE_TELEMAC2D,GAI_CAS,GAI_DICO)
        ENDIF

        ! TOMAWAC Coupling
        IF(INCLUS(COUPLING,'TOMAWAC')) THEN
!
          IF(INCLUS(COUPLING,'TOMAWAC2')) CALL INIT_COUPLE
          CALL PRINT_HEADER(CODE_TOMAWAC,CODE_TELEMAC2D)
!
          CALL T2D_WAC_CPL_UPDATE()
          CALL LECDON_TOMAWAC(WAC_CAS,WAC_DICO)
        ENDIF


        ! WAQTEL Coupling
        IF(INCLUS(COUPLING,'WAQTEL')) THEN
!
          CALL PRINT_HEADER(CODE_WAQTEL,CODE_TELEMAC2D)
!
          CALL LECDON_WAQTEL(WAQ_CAS,WAQ_DICO)
        ENDIF
        ! KHIONE Coupling
        IF(INCLUS(COUPLING,'KHIONE')) THEN
!
          CALL PRINT_HEADER(CODE_KHIONE,CODE_TELEMAC2D)
!
          CALL LECDON_KHIONE(ICE_CAS,ICE_DICO)
        ENDIF
!
      END SUBROUTINE t2d_read_case
