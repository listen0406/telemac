      !~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      !BRIEF ALLOCATE ALL OF TELEMAC2D VARIABLES
      !~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      !
      !HISTORY Y AUDOUIN (EDF R&D, LNHE)
      !+       21/08/2013
      !+       V6P3
      !+       CREATION OF THE FILE
      !
      !~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      !PARAM INST   [IN,OUT]    THE INSTANCE
      !PARAM IERR      [OUT]    0 IF SUBROUTINE SUCCESSFULL,
      !+                        ERROR ID OTHERWISE
      !~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      SUBROUTINE T2D_ALLOCATION(USE_REAL_NAME, IERR)

        USE BIEF
        USE INTERFACE_TELEMAC2D, DUMMY => T2D_ALLOCATION
        USE DECLARATIONS_TELEMAC2D
        USE DECLARATIONS_TELEMAC, ONLY : COUPLING
        USE DECLARATIONS_SPECIAL
        USE DECLARATIONS_WAQTEL,  ONLY : WAQ_FILES,MAXLU_WAQ
        USE DECLARATIONS_KHIONE,  ONLY : ICE_FILES,MAXLU_ICE
        USE DECLARATIONS_GAIA,    ONLY : GAI_FILES,MAXLU_GAI
        USE DECLARATIONS_SISYPHE, ONLY : SIS_FILES,MAXLU_SIS
        USE DECLARATIONS_TOMAWAC, ONLY : WAC_FILES,MAXLU_WAC,
     &    WACGEO, MESH_TOM=>MESH, COUROU_TEL, VENT_TEL, COPSIS_TEL
        USE INTERFACE_WAQTEL, ONLY: POINT_WAQTEL
        USE COUPLE_MOD

        IMPLICIT NONE
!
        LOGICAL, INTENT(IN) :: USE_REAL_NAME
        INTEGER,            INTENT(OUT) :: IERR
!
        IERR = 0
!
!       OPENS THE FILES FOR TELEMAC2D
!
        CALL BIEF_OPEN_FILES(CODE_TELEMAC2D,T2D_FILES,
     &                       MAXLU_T2D,
     &                       WORKING_PATH,LEN_WORKING_PATH,
     &                       1,USE_REAL_NAME)
!
!-----------------------------------------------------------------------
!
!     ALLOCATES MEMORY
!
        CALL POINT_TELEMAC2D
!
!-----------------------------------------------------------------------
!
        ! SISYPHE Coupling
        IF(INCLUS(COUPLING,'SISYPHE')) THEN
!
          CALL BIEF_OPEN_FILES(CODE_SISYPHE,SIS_FILES,MAXLU_SIS,
     &                         WORKING_PATH,LEN_WORKING_PATH,
     &                         2,USE_REAL_NAME)
!
!         RESETS TELEMAC2D CONFIGURATION
!
          CALL CONFIG_CODE(1)
!
!         MEMORY ORGANISATION
!
          CALL POINT_SISYPHE
!
        ENDIF
        ! GAIA coupling
        IF(INCLUS(COUPLING,'GAIA')) THEN
!
          CALL BIEF_OPEN_FILES(CODE_GAIA,GAI_FILES,MAXLU_GAI,
     &                         WORKING_PATH,LEN_WORKING_PATH,
     &                         2,USE_REAL_NAME)
!
!         RESETS TELEMAC2D CONFIGURATION
!
          CALL CONFIG_CODE(1)
!
!         MEMORY ORGANISATION
!
          CALL POINT_GAIA
!
        ENDIF

        ! TOMAWAC Coupling
        IF(INCLUS(COUPLING,'TOMAWAC')) THEN
          CALL BIEF_OPEN_FILES(CODE_TOMAWAC,WAC_FILES,MAXLU_WAC,
     &                         WORKING_PATH,LEN_WORKING_PATH,
     &                         3,USE_REAL_NAME)
!
!         RESETS TELEMAC2D CONFIGURATION
!
          CALL CONFIG_CODE(1)
!         SET TELEMAC PARAMETERS IN TOMAWAC
          COUROU_TEL = COUROU
          VENT_TEL   = VENT
          COPSIS_TEL = INCLUS(COUPLING,'SISYPHE').OR.
     &                 INCLUS(COUPLING,'GAIA')

!
!         MEMORY ORGANISATION
!
          CALL POINT_TOMAWAC

!         COUPLING WITH MESHES THAT ARE NOT EQUAL
!         SENDING DATA FROM TELEMAC TO TOMAWAC
          IF(INCLUS(COUPLING,'TOMAWAC2')) THEN
            CALL ADD_SENDER(MESH,1)
            CALL ADD_RECEIVER(MESH_TOM,WAC_FILES(WACGEO),
     &      'TEL2TOM         ',1)

!           SENDING DATA FROM TOMAWAC TO TELEMAC
            CALL ADD_SENDER(MESH_TOM,2)
            CALL ADD_RECEIVER(MESH,T2D_FILES(T2DGEO),
     &           'TOM2TEL         ',2)
          ENDIF
        ENDIF

        ! WAQTEL Coupling
        IF(INCLUS(COUPLING,'WAQTEL')) THEN
!
          CALL BIEF_OPEN_FILES(CODE_WAQTEL,WAQ_FILES,MAXLU_WAQ,
     &                         WORKING_PATH,LEN_WORKING_PATH,
     &                         4,USE_REAL_NAME)
!
!         RESETS TELEMAC2D CONFIGURATION
!
          CALL CONFIG_CODE(1)
!
!         MEMORY ORGANISATION
!
          CALL POINT_WAQTEL(MESH,IELMT)
!
        ENDIF
        ! KHIONE Coupling
        IF(INCLUS(COUPLING,'KHIONE')) THEN
!
          CALL BIEF_OPEN_FILES(CODE_KHIONE,ICE_FILES,MAXLU_ICE,
     &                         WORKING_PATH,LEN_WORKING_PATH,
     &                         5,USE_REAL_NAME)
!
!         RESETS TELEMAC2D CONFIGURATION
!
          CALL CONFIG_CODE(1)
!
!         MEMORY ORGANISATION
!
          CALL POINT_KHIONE(MESH,IELMT)
!
        ENDIF
!
!
      END SUBROUTINE T2D_ALLOCATION
