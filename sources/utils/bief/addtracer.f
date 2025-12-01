!> @brief adds tracer to the existing list of tracers
!!        Re-working NAMETRAC to avoid conflicting naming convention
!!        between user defined tracers, water quality processes and
!!        ice processes.
!!        If NAME1 or NAME2 are already in NAMETRAC, then ITRAC takes
!!        the index of that tracer. Otherwise, a new tracer is added to
!!        NAMETRAC and MTRAC is increased by one.
!!
!! @param[in,out] NAMETRAC TABLE CONTAINING TRACERS' NAMES
!! @param[in,out] MTRAC    TOTAL NUMBER OF TRACERS, COULD VARY HERE
!! @param[in]     MAXTRA   MAXIMUM NUMBER OF TRACERS, DIMENSION OF NAMETRAC
!! @param[in,out] ITRAC    FINAL INDEX OF THE TRACER
!! @param[in]     ADD      OPTIONAL: WHETHER TO ADD THE TRACER OR NOT
!! @param[in]     NAME1    NAME IN FRENCH OF THE TRACER TO ADD
!! @param[in]     NAME2    NAME IN ENGLISH OF THE TRACER TO ADD
!! @param[in]     UNIT0    UNIT OF THE TRACER TO ADD
      SUBROUTINE ADDTRACER
     &  (NAMETRAC,MTRAC,MAXTRA,ITRAC,ADD,NAME1,NAME2,UNIT0)
!
      USE DECLARATIONS_SPECIAL
      USE BIEF, EX_ADDTRACER => ADDTRACER
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
      INTEGER,           INTENT(INOUT):: MTRAC,ITRAC
      INTEGER,           INTENT(IN)   :: MAXTRA
      CHARACTER(LEN=32), INTENT(INOUT):: NAMETRAC(*)
      CHARACTER(LEN=16), INTENT(IN)   :: NAME1,NAME2,UNIT0
      LOGICAL,           INTENT(IN)   :: ADD
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!-----------------------------------------------------------------------
      INTEGER :: I
!-----------------------------------------------------------------------
      ITRAC = 0
      DO I = 1,MTRAC
        IF( NAMETRAC(I)(1:16) .EQ. NAME1 ) THEN
          ITRAC = I
        ELSEIF( NAMETRAC(I)(1:16) .EQ. NAME2 ) THEN
          ITRAC = I
        ENDIF
      ENDDO
      IF( ITRAC.EQ.0 .AND. ADD) THEN
        MTRAC = MTRAC + 1
        ITRAC = MTRAC
        IF(MTRAC.GT.MAXTRA) THEN
          WRITE(LU,*) 'ADDTRACER: TRACERS NUMBER BIGGER THAN MAX NUMBER'
          WRITE(LU,*) '           INCREASE THE VALUE OF THE KEYWORD '//
     &                'MAXIMUM NUMBER OF TRACERS'
          CALL PLANTE(1)
          STOP
        ENDIF
        IF(LNG.EQ.LNG_FR)THEN
          NAMETRAC(ITRAC) = NAME1 // UNIT0
        ELSE
          NAMETRAC(ITRAC) = NAME2 // UNIT0
        ENDIF
      ENDIF
!-----------------------------------------------------------------------
      RETURN
      END SUBROUTINE
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
