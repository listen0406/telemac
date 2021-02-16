      !~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      !BRIEF FINALIZE A TELEMAC2D RUN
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
!
      SUBROUTINE T2D_FINALIZE(FINISH,IERR)
!
        USE BIEF
        USE INTERFACE_TELEMAC2D, DUMMY => T2D_FINALIZE
        USE DECLARATIONS_TELEMAC2D
        USE DECLARATIONS_TELEMAC, ONLY: COUPLING
        USE DECLARATIONS_SPECIAL
        USE DECLARATIONS_WAQTEL,  ONLY : WAQ_FILES,MAXLU_WAQ
        USE DECLARATIONS_KHIONE,  ONLY : ICE_FILES,MAXLU_ICE
        USE DECLARATIONS_GAIA,    ONLY : GAI_FILES,MAXLU_GAI
        USE DECLARATIONS_SISYPHE, ONLY : SIS_FILES,MAXLU_SIS
        USE DECLARATIONS_TOMAWAC, ONLY : WAC_FILES,MAXLU_WAC
        USE COUPLE_MOD

        IMPLICIT NONE

        LOGICAL,            INTENT(IN) :: FINISH
        INTEGER,            INTENT(OUT) :: IERR
!
        IERR = 0
!
        CALL BIEF_CLOSE_FILES(T2D_FILES,
     &                        MAXLU_T2D,FINISH)
!
!-----------------------------------------------------------------------
!
        IF(INCLUS(COUPLING,'SISYPHE')) THEN
          CALL CONFIG_CODE(2)
          CALL BIEF_CLOSE_FILES(SIS_FILES,MAXLU_SIS,.FALSE.)
          CALL DEALL_SISYPHE
        ENDIF
!
        IF(INCLUS(COUPLING,'GAIA')) THEN
          CALL CONFIG_CODE(6)
          CALL BIEF_CLOSE_FILES(GAI_FILES,MAXLU_GAI,.FALSE.)
          CALL DEALL_GAIA
        ENDIF
!
        IF(INCLUS(COUPLING,'TOMAWAC')) THEN
          CALL CONFIG_CODE(3)
          CALL BIEF_CLOSE_FILES(WAC_FILES,MAXLU_WAC,.FALSE.)
          IF(INCLUS(COUPLING,'TOMAWAC2')) CALL END_COUPLE
          CALL DEALL_TOMAWAC()
        ENDIF
        IF(INCLUS(COUPLING,'WAQTEL')) THEN
          CALL CONFIG_CODE(4)
          CALL BIEF_CLOSE_FILES(WAQ_FILES,MAXLU_WAQ,.FALSE.)
          CALL DEALL_WAQTEL()
        ENDIF
        IF(INCLUS(COUPLING,'KHIONE')) THEN
          CALL CONFIG_CODE(5)
          CALL BIEF_CLOSE_FILES(ICE_FILES,MAXLU_ICE,.FALSE.)
          CALL DEALL_KHIONE()
        ENDIF
!
!-----------------------------------------------------------------------
!
!       DEALLOCATE ALL OF BIEF AND TELEMAC2D ARRAYS
        CALL DEALL_TELEMAC2D(.TRUE.)
        CALL DEALL_BIEF()
!
        WRITE(LU,11)
11      FORMAT(1X,///,1X,'CORRECT END OF RUN',///)
!
!       TIME OF END OF COMPUTATION
!
        CALL DATE_AND_TIME(VALUES=END_TIME)
        CALL ELAPSE(START_TIME,END_TIME)

        ! Closing log files
        IF(IPID.NE.0) THEN
          CLOSE(LU)
        ELSE
          IF(.NOT.STD_OUTPUT) CLOSE(LU)
        ENDIF
!
      END SUBROUTINE T2D_FINALIZE
