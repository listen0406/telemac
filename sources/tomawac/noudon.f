!> @brief READS THE CURRENT AND WATER DEPTH
!!        FOR THE CURRENT TIME STEP
!!
!! @param[in,out] F1       FIRST VARIABLE TO READ
!! @param[in]     NAME1    NAME OF FIRST VARIABLE
!! @param[in]     MODE1    MODE: 0= DO NOT READ
!!                         1= READ IF PRESENT
!! @param[in,out] F2       SECOND VARIABLE TO READ
!! @param[in]     NAME2    NAME OF SECOND VARIABLE
!! @param[in]     MODE2    LIKE MODE1 FOR SECOND VARIABLE
!! @param[in,out] F3       THIRD VARIABLE TO READ
!! @param[in]     NAME3    NAME OF THIRD VARIABLE
!! @param[in]     MODE3    LIKE MODE1 FOR THIRD VARIABLE
!! @param[in]     NPOIN    NUMBER OF POINTS IN 2D MESH
!! @param[in]     NDON     LOGICAL UNIT NUMBER OF THA DATA FILE
!! @param[in]     FFORMAT  DATA FILE FORMAT
!! @param[in]     AT       COMPUTATION TIME
!! @param[in,out] TV1      TIME T1 IN THE DATA FILE
!! @param[in,out] TV2      TIME T2 IN THE DATA FILE
!! @param[in,out] F11      DATA VALUES AT TIME TV1 IN THE DATA FILE FOR F1
!! @param[in,out] F12      DATA VALUES AT TIME TV2 IN THE DATA FILE FOR F1
!! @param[in,out] F21      DATA VALUES AT TIME TV1 IN THE DATA FILE FOR F2
!! @param[in,out] F22      DATA VALUES AT TIME TV2 IN THE DATA FILE FOR F2
!! @param[in,out] F31      DATA VALUES AT TIME TV1 IN THE DATA FILE FOR F3
!! @param[in,out] F32      DATA VALUES AT TIME TV2 IN THE DATA FILE FOR F3
!! @param[in]     INDIC    FILE FORMAT
!! @param[in]     CHDON    NAME OF THE VARIABLE READ FROM THE DATA FILE
!! @param[in,out] NVAR     NUMBER OF VARIABLES TO BE READ
!! @param[in]     TEXTE    NAMES OF VARIABLES IN SERAFIN FILE
!! @param[in,out] TROUVE   3 LOGICAL, WILL SAY IF VARIABLES HAVE BEEN FOUND
!! @param[in]     UNITIME  UNIT OF TIME IN FILE
!! @param[in]     PHASTIME TIME SHIFT IN FILE
      SUBROUTINE NOUDON
     &     (F1,NAME1,MODE1, F2,NAME2,MODE2,F3,NAME3,MODE3,
     &     NPOIN,NDON,FFORMAT,AT,TV1,TV2,
     &     F11,F12,F21,F22,F31,F32,INDIC,CHDON,NVAR,TEXTE,
     &     TROUVE,UNITIME,PHASTIME)
!
      USE BIEF
      USE DECLARATIONS_TOMAWAC,ONLY: DEBUG, RECORD_TIDE1, RECORD_TIDE2
      USE INTERFACE_TOMAWAC, EX_NOUDON => NOUDON
      USE INTERFACE_HERMES
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!     +-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NDON,NPOIN,INDIC
      INTEGER, INTENT(INOUT)          :: NVAR
      INTEGER, INTENT(IN)             :: MODE1,MODE2,MODE3
      DOUBLE PRECISION, INTENT(INOUT) :: F1(NPOIN),F2(NPOIN),F3(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: F11(NPOIN),F21(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: F12(NPOIN),F22(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: F31(NPOIN),F32(NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: AT,UNITIME,PHASTIME
      DOUBLE PRECISION, INTENT(INOUT) :: TV1,TV2
      CHARACTER(LEN=8), INTENT(IN)    :: FFORMAT
      CHARACTER(LEN=7), INTENT(IN)    :: CHDON
      CHARACTER(LEN=32),INTENT(IN)    :: NAME1,NAME2,NAME3
      CHARACTER(LEN=32),INTENT(IN)    :: TEXTE(30)
      LOGICAL, INTENT(INOUT)          :: TROUVE(3)
!
!     +-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,J,MODE(3)
      DOUBLE PRECISION COEF
      CHARACTER(LEN=32) NAME(3),FULL_NAME(3)
      CHARACTER(LEN=16), ALLOCATABLE :: VAR_NAME(:), VAR_UNIT(:)
      CHARACTER(LEN=32) COMPONENT
      LOGICAL :: COUUT=.FALSE., MARUT=.FALSE.
      DOUBLE PRECISION :: TIME1,TIME2
      INTEGER :: IERR
!
!-----------------------------------------------------------------------
!
      MODE(1)=MODE1
      MODE(2)=MODE2
      MODE(3)=MODE3
      NAME(1)=NAME1
      NAME(2)=NAME2
      NAME(3)=NAME3
      DO J=1,3
        TROUVE(J)=.FALSE.
      ENDDO
!
!-----------------------------------------------------------------------
!
      IF(AT.GT.TV2) THEN
!
        IF(DEBUG.GT.0) THEN
          WRITE(LU,*) '   NOUDON : READING A NEW RECORD'
        ENDIF
!
        IF(INDIC.EQ.3) THEN
!
!     ------------------------------------------------------------------
!     READS A SELAFIN FILE OF TYPE: TELEMAC
!     ------------------------------------------------------------------
!
!     The test is useless as fields have already been checked for
!     the initial value
!
          CALL GET_DATA_NVAR(FFORMAT,NDON,NVAR,IERR)
          CALL CHECK_CALL(IERR,'NOUDON:GET_DATA_NVAR')
!
          ALLOCATE(VAR_NAME(NVAR),STAT=IERR)
          CALL CHECK_ALLOCATE(IERR,'NOUDON:VAR_NAME')
          ALLOCATE(VAR_UNIT(NVAR),STAT=IERR)
          CALL CHECK_ALLOCATE(IERR,'NOUDON:VAR_UNIT')
          CALL GET_DATA_VAR_LIST(FFORMAT,NDON,NVAR,VAR_NAME,VAR_UNIT,
     &                           IERR)
          CALL CHECK_CALL(IERR,'NOUDON:GET_DATA_VAR_LIST')
          DO I=1,NVAR
            COMPONENT (1:16) = VAR_NAME(I)
            COMPONENT (17:32) = VAR_UNIT(I)
! CHECK IF THE VARIABLES ARE IN THE FILE
            DO J=1,3
              IF((COMPONENT.EQ.NAME(J)).AND.
     &             MODE(J).GT.0) THEN
                TROUVE(J) = .TRUE.
                FULL_NAME(J) = NAME(J)
              ENDIF
            ENDDO
          ENDDO
          DEALLOCATE(VAR_NAME)
          DEALLOCATE(VAR_UNIT)
!
!     Look for the two records before and after at for the interpolation
          CALL GET_DATA_TIME(FFORMAT,NDON,RECORD_TIDE1,TIME1,IERR)
          CALL CHECK_CALL(IERR,'NOUDON:GET_DATA_TIME')
          TV1=(TIME1-PHASTIME)*UNITIME
          DO
            CALL GET_DATA_TIME(FFORMAT,NDON,RECORD_TIDE2,TIME2,IERR)
            CALL CHECK_CALL(IERR,'NOUDON:GET_DATA_TIME')
            TV2=(TIME2-PHASTIME)*UNITIME
            IF(TV2.LT.AT) THEN
              IF(DEBUG.GT.0) THEN
                WRITE(LU,*) ' NOUDON: JUMP OF 1 DATA RECORD'
              ENDIF
              RECORD_TIDE1 = RECORD_TIDE2
              RECORD_TIDE2 = RECORD_TIDE2 + 1
              TV1 = TV2
            ELSE
              EXIT
            ENDIF
          ENDDO
!     Check if all the variables are found for record1
          DO J=1,3
            IF(MODE(J).EQ.2.AND..NOT.TROUVE(J)) THEN
              WRITE(LU,*) 'NOUDON: VARIABLE ',NAME1,' NOT FOUND'
              WRITE(LU,*) TRIM(NAME(J)(1:16))
              CALL PLANTE(1)
              STOP
            ELSEIF(MODE(J).GT.0.AND.TROUVE(J)) THEN
              IF(DEBUG.GT.0) THEN
                WRITE(LU,*) 'VARIABLE ',J,' READ (',
     &               TRIM(NAME(J)(1:16)),') AT TIME ',TV1
              ENDIF
!     Read the data for variable j on record1
              IF(J.EQ.1) THEN
                CALL GET_DATA_VALUE(FFORMAT,NDON,RECORD_TIDE1,
     &               FULL_NAME(J),F11,NPOIN,IERR)
              ELSEIF(J.EQ.2) THEN
                CALL GET_DATA_VALUE(FFORMAT,NDON,RECORD_TIDE1,
     &               FULL_NAME(J),F21,NPOIN,IERR)
              ELSEIF(J.EQ.3) THEN
                CALL GET_DATA_VALUE(FFORMAT,NDON,RECORD_TIDE1,
     &               FULL_NAME(J),F31,NPOIN,IERR)
              ENDIF
            ENDIF
          ENDDO
!     Reads the variables
!
!     Check if all the variables are found for record2
          DO J=1,3
            IF(MODE(J).EQ.2.AND..NOT.TROUVE(J)) THEN
              WRITE(LU,*) 'NOUDON: VARIABLE ',NAME1,' NOT FOUND'
              WRITE(LU,*) NAME(J)
              CALL PLANTE(1)
              STOP
            ELSEIF(MODE(J).GT.0.AND.TROUVE(J)) THEN
              IF(DEBUG.GT.0) THEN
                WRITE(LU,*) 'VARIABLE ',J,' READ (',
     &               TRIM(NAME(J)(1:16)),') AT TIME ',TV2
              ENDIF
!     Reads the data for variable j on record2
              IF(J.EQ.1) THEN
                CALL GET_DATA_VALUE(FFORMAT,NDON,RECORD_TIDE2,
     &               FULL_NAME(J),F12,NPOIN,IERR)
              ELSEIF(J.EQ.2) THEN
                CALL GET_DATA_VALUE(FFORMAT,NDON,RECORD_TIDE2,
     &               FULL_NAME(J),F22,NPOIN,IERR)
              ELSEIF(J.EQ.3) THEN
                CALL GET_DATA_VALUE(FFORMAT,NDON,RECORD_TIDE2,
     &               FULL_NAME(J),F32,NPOIN,IERR)
              ENDIF
            ENDIF
          ENDDO
!
        ELSEIF(INDIC.EQ.4) THEN
!
!     ---------------------------------------------------------------------
!     READS A USER-DEFINED FILE FORMAT
!     ---------------------------------------------------------------------
!
          IF(CHDON(1:1).EQ.'C') THEN
            TROUVE(1)=.TRUE.
            TROUVE(2)=.TRUE.
            COUUT=.TRUE.
            CALL COUUTI(NDON,FFORMAT)
          ELSEIF(CHDON(1:1).EQ.'H') THEN
            TROUVE(3)=.TRUE.
            MARUT=.TRUE.
            CALL MARUTI(NDON,FFORMAT)
          ENDIF
!
        ELSE
!
          WRITE(LU,*) '************************************************'
          WRITE(LU,*)'NOUDON : UNKNOWN INDICATOR OF FORMAT : ',INDIC
          WRITE(LU,*) '************************************************'
          CALL PLANTE(1)
        ENDIF
!
      ELSE
!
        TROUVE(1)=.FALSE.
        TROUVE(2)=.FALSE.
        TROUVE(3)=.FALSE.
        DO I=1,NVAR
          DO J=1,3
            IF((TEXTE(I).EQ.NAME(J)).AND.
     &           MODE(J).GT.0) THEN
              TROUVE(J)=.TRUE.
            ENDIF
          ENDDO
        ENDDO
        IF(COUUT) THEN
          TROUVE(1)=.TRUE.
          TROUVE(2)=.TRUE.
        ENDIF
        IF(MARUT) TROUVE(3)=.TRUE.
!
      ENDIF
!
!     --------------------------------------------------------------
!     INTERPOLATES
!     --------------------------------------------------------------
!
      IF(ABS(TV1-TV2).GT.1.D-30)  THEN
        COEF=(AT-TV1)/(TV2-TV1)
      ELSE
        COEF=0
      ENDIF
!
      IF(TROUVE(1)) THEN
        DO I=1,NPOIN
          F1(I)=(F12(I)-F11(I))*COEF+F11(I)
        ENDDO
      ENDIF
!
      IF(TROUVE(2)) THEN
        DO I=1,NPOIN
          F2(I)=(F22(I)-F21(I))*COEF+F21(I)
        ENDDO
      ENDIF
!
      IF(TROUVE(3)) THEN
        DO I=1,NPOIN
          F3(I)=(F32(I)-F31(I))*COEF+F31(I)
        ENDDO
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
