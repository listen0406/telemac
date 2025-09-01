!> @brief
!!
!! @param[in,out] FILES  ARRAY OF BIEF_FILE STRUCTURES
!! @param[in]     NFILES TOTAL NUMBER OF FILES
!! @param[in]     PEXIT  LOGICAL, IF YES, P_EXIT WILL BE CALLED
!!                       TO STOP PARALLELISM
      SUBROUTINE BIEF_CLOSE_FILES
     &(FILES,NFILES,PEXIT)
!
      USE BIEF, EX_BIEF_CLOSE_FILES => BIEF_CLOSE_FILES
!
      USE DECLARATIONS_TELEMAC
      USE INTERFACE_HERMES
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER          , INTENT(IN)     :: NFILES
      LOGICAL, INTENT(IN)               :: PEXIT
      TYPE(BIEF_FILE)   , INTENT(INOUT) :: FILES(NFILES)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,IERR
!
!-----------------------------------------------------------------------
!
      DO I=1,NFILES
!
        IF(FILES(I)%NAME(1:1).NE.' ') THEN
!
!         CLOSES THE FILE
!
          IF(FILES(I)%TYPE.EQ.'CONLIM') CYCLE
          IF((FILES(I)%FMT(1:7).EQ.'SERAFIN')
     &       .OR.(FILES(I)%FMT.EQ.'MED     ')) THEN
            IF(FILES(I)%TYPE(1:4).EQ.'SCAL') THEN
              IF(IPID.EQ.0.OR.FILES(I)%ACTION(1:4).EQ.'READ') THEN
                CALL CLOSE_BND(FILES(I)%FMT, FILES(I)%LU, IERR)
                CALL CHECK_CALL(IERR,'BIEF_CLOSE_FILE:CLOSE_BND')
                CALL CLOSE_MESH(FILES(I)%FMT, FILES(I)%LU, IERR)
                CALL CHECK_CALL(IERR,'BIEF_CLOSE_FILE:CLOSE_MESH')
              ENDIF
            ELSE
              CALL CLOSE_BND(FILES(I)%FMT, FILES(I)%LU, IERR)
              CALL CHECK_CALL(IERR,'BIEF_CLOSE_FILE:CLOSE_BND')
              CALL CLOSE_MESH(FILES(I)%FMT, FILES(I)%LU, IERR)
              CALL CHECK_CALL(IERR,'BIEF_CLOSE_FILE:CLOSE_MESH')
            ENDIF
          ELSE
            CLOSE(FILES(I)%LU)
          ENDIF
!
        ENDIF
!
      ENDDO
!
!-----------------------------------------------------------------------
!
!     PARALLEL MODE: STOPS IF PEXIT
!
      IF(PEXIT) CALL P_EXIT
!
!-----------------------------------------------------------------------
!
      RETURN
      END
