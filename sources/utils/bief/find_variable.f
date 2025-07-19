!                   ************************
                    SUBROUTINE FIND_VARIABLE
!                   ************************
!
     &(FFORMAT,FID,VAR_NAME,RES,N,IERR,TIME,EPS_TIME,RECORD,
     & TIME_RECORD, OFFSET, FILEOBJ,MESH)
!
!***********************************************************************
! HERMES   V7P2
!***********************************************************************
!
!brief    Returns the value for each point of a given variable,
!+        for a given time or a given record.
!+        This subroutine can interpolate from two time steps
!+        if the time does not exist in the file with an accuracy of EPS.
!+
!+        If no optional parameter is given, the last record is chosen.
!+
!+        It is possible to use this routine to read data on a different 
!+        mesh. These data are then interpolated automatically using 
!+        linear interpolation. For nodes that are outside the data mesh,
!+        nearest neighbour interpolation is used. 
!+        In order to use this functionality, one needs to add the
!+        optional input arguments FILEOBJ and MESH. Note that this works
!+        only for variables that change in time.
!+
!+        In the default version, find_variable reads the data at the time step
!+        before and after the requested time each time it is called.
!+        This can lead to very large IO making calculation inefficient,
!+        There is the option to store the data being read, such that IO is only
!+.       performed when the requested time is past the lat read time step.
!+        In order for this to work, one needs
!+        to add the optional input argument FILEOBJ.
!+
!+
!+        Accepted formats so far: 'SERAFIN ', 'SERAFIND', 'MED     '
!
!history  Y. AUDOUIN (EDF LAB, LNHE)
!+        28/07/2015
!+        V7P1
!+   First version.
!
!history  J-M HERVOUET (EDF LAB, LNHE)
!+        10/06/2016
!+        V7P2
!+   Just a message corrected.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| EPS_TIME       |-->| EPSILON TO DETERMINE IF TWO TIMES ARE EQUAL
!|                |   | IF NOT PRESENT, CONSIDERED TO BE 0.D0
!| IERR           |<--| 0 IF NO ERROR DURING THE EXECUTION
!| FFORMAT        |-->| FORMAT OF THE FILE
!| FID            |-->| FILE LOGICAL UNIT
!| RECORD         |-->| RECORD OF RESULTS IN THE FILE THAT SHOULD BE
!|                |   | TAKEN. RECORD = -1 TAKES THE LAST RECORD.
!| RES            |<->| VALUE FOR EACH POINT AT TIME STEP RECORD
!|                |   | FOR THE VARIABLE VAR_NAME
!| TIME           |-->| TIME TO INTERPOLATE FROM THE FILE
!| TIME_RECORD    |<--| TIME OF THE RECORD THAT HAS BEEN CHOSEN
!| VAR_NAME       |-->| VARIABLE FOR WHICH WE NEED THE VALUE
!| N              |-->| SIZE OF EXPECTED RES_VALUE
!| OFFSET         |-->| OFFSET FOR TIME
!| FILEOBJ        |-->| THE FILE OBJECTED, USED TO STORE DATA TEMPORARILY
!| MESH           |-->| MESH AT WHICH THE DATA SHOULD BE INTERPOLATED

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF, ONLY : DATE_MJD2SEC, BIEF_FILE, BIEF_MESH
      USE FIND_VARIABLE_ROUTINES
      USE INTERFACE_HERMES
      USE DECLARATIONS_SPECIAL
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=8),  INTENT(IN)    :: FFORMAT
      INTEGER,           INTENT(IN)    :: FID
      CHARACTER(LEN=16), INTENT(IN)    :: VAR_NAME
      INTEGER,           INTENT(IN)    :: N
      DOUBLE PRECISION,  INTENT(INOUT) :: RES(N)
      INTEGER,           INTENT(INOUT) :: IERR
      DOUBLE PRECISION,  INTENT(IN)   , OPTIONAL :: EPS_TIME,TIME
      INTEGER,           INTENT(IN)   , OPTIONAL :: RECORD
      DOUBLE PRECISION,  INTENT(INOUT), OPTIONAL :: TIME_RECORD
      DOUBLE PRECISION,  INTENT(IN), OPTIONAL :: OFFSET
      TYPE (BIEF_FILE),  INTENT(INOUT), OPTIONAL :: FILEOBJ
      TYPE(BIEF_MESH),   INTENT(IN)   , OPTIONAL :: MESH

!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER RECORD1,RECORD2
      DOUBLE PRECISION :: TIME1,TIME2,COEF,COEF2,EPS
      DOUBLE PRECISION, POINTER :: RES2(:)
      INTEGER NTIMESTEP,I
      INTEGER :: RRECORD
      CHARACTER(LEN=16), ALLOCATABLE :: VAR_LIST(:)
      CHARACTER(LEN=16), ALLOCATABLE :: UNIT_LIST(:)
      INTEGER :: NVAR
      DOUBLE PRECISION :: TEL_OFFSET1
      INTEGER, DIMENSION(6) :: DATE
      DOUBLE PRECISION :: OFFSET_FILE
      DOUBLE PRECISION :: TIME_FULL
      INTEGER :: FILEIND
      LOGICAL :: TIME_MATCHES, UPDATE_DATA, GET_TIME_LIMS
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IF(PRESENT(OFFSET)) THEN
        TEL_OFFSET1 = OFFSET
      ELSE
        TEL_OFFSET1 = 0.D0
      ENDIF

!----------------------------------------------------------------------

      IF(PRESENT(TIME)) THEN
!
!       TIME ASKED
!
!       EPSILON TO BE CONSIDERED
        IF(PRESENT(EPS_TIME))THEN
          EPS=EPS_TIME
        ELSE
          EPS=0.D0
        ENDIF

        IF (PRESENT(FILEOBJ)) THEN
          IF (.NOT.FILEOBJ%IS_INITIALIZED) THEN
            IF (PRESENT(MESH)) THEN
              CALL FIND_VARIABLE_PREPARE(FILEOBJ,MESH)
            ELSE
              CALL FIND_VARIABLE_PREPARE(FILEOBJ)
            ENDIF
            GET_TIME_LIMS = .TRUE.
          ELSE
            GET_TIME_LIMS = .FALSE.
          ENDIF
          CALL FIND_VARIABLE_OBJ_PREPARE(FILEOBJ,N,VAR_NAME,FILEIND)
        ELSE
          GET_TIME_LIMS = .TRUE.
        ENDIF


!
!       GET THE NUMBER OF TIME STEPS
!
        CALL GET_DATA_NTIMESTEP(FFORMAT,FID,NTIMESTEP,IERR)
        CALL CHECK_CALL(IERR,'FIND_VARIABLE:GET_DATA_TIME:REC1')
!
!       IDENTIFY THE TWO RECORDS IN BETWEEN OUR TIME
!
        !process the offsets from the reference time
        IF (TEL_OFFSET1.GE.1.D-16) THEN
          CALL GET_MESH_DATE(FFORMAT, FID, DATE, IERR)
          IF (ANY(DATE.NE.0)) THEN
            OFFSET_FILE = DATE_MJD2SEC(DATE(1:3),DATE(4:6))
            TIME_FULL = TIME + TEL_OFFSET1
          ELSE
            TIME_FULL = TIME
            OFFSET_FILE = 0.D0
          ENDIF
        ELSE
          TIME_FULL = TIME
          OFFSET_FILE = 0.D0
        ENDIF

        !find the times in the file if needed
        IF (GET_TIME_LIMS) THEN
          RECORD1 = 0
          RECORD2 = NTIMESTEP-1
          CALL GET_DATA_TIME(FFORMAT,FID,RECORD1,TIME1,IERR)
          CALL CHECK_CALL(IERR,'FIND_VARIABLE:GET_DATA_TIME:REC1')
          CALL GET_DATA_TIME(FFORMAT,FID,RECORD2,TIME2,IERR)
          CALL CHECK_CALL(IERR,'FIND_VARIABLE:GET_DATA_TIME:REC2')
          TIME1 = TIME1+OFFSET_FILE
          TIME2 = TIME2+OFFSET_FILE
          !store time limits
          IF (PRESENT(FILEOBJ)) THEN
            FILEOBJ%TIME_FIRST = TIME1
            FILEOBJ%TIME_LAST  = TIME2
            FILEOBJ%REC_NEW(FILEIND) =  -1
            FILEOBJ%TIME_NEW(FILEIND) =-HUGE(0.0D0)
          ENDIF
        ELSE
        ! in this case the file limits are in file_obj
          IF (PRESENT(FILEOBJ)) THEN
            TIME1 = FILEOBJ%TIME_FIRST
            TIME2 = FILEOBJ%TIME_LAST
          ELSE
         !this should newer happen
           WRITE (LU,*) 'SOMETHING IS SERIOUSLY WRONG'
           CALL PLANTE(1)
          ENDIF
        ENDIF

!
!       Quick check to see if the time is indeed within the first
!       and last time step of the file
!
        IF((TIME1.GT.TIME_FULL.AND.ABS(TIME1-TIME_FULL).GT.EPS)
     & .OR.(TIME2.LT.TIME_FULL.AND.ABS(TIME2-TIME_FULL).GT.EPS)) THEN
          WRITE(LU,*) 'TIME: ',TIME_FULL,
     &                'IS NOT WITHIN THE RANGE',
     &                ' OF THE FILE I.E.[',
     &                TIME1,'-',TIME2,']'
          CALL PLANTE(1)
          STOP
        ENDIF
!
!----------------------------------------------------------------------
        IF (PRESENT(FILEOBJ)) THEN
          !find the correct record
          RECORD2 = FILEOBJ%REC_NEW( FILEIND)
          TIME2   = FILEOBJ%TIME_NEW(FILEIND)

          DO WHILE ((TIME2.LT.TIME_FULL).AND.
     &             (ABS(TIME2-TIME_FULL).GT.EPS))
            RECORD2 = RECORD2 + 1
            TIME1 = TIME2
            CALL GET_DATA_TIME(FFORMAT,FID,RECORD2,TIME2,IERR)
            TIME2 = TIME2+OFFSET_FILE
            CALL CHECK_CALL(IERR,'FIND_VARIABLE:GET_DATA_TIME:REC1')
          ENDDO

          !find out which update is needed
          TIME_MATCHES = ABS(TIME2-TIME_FULL).LE.EPS
          UPDATE_DATA = (FILEOBJ%REC_NEW(FILEIND).NE.RECORD2)

          IF (UPDATE_DATA) THEN
           ! copy new data to old data
            IF (.NOT. TIME_MATCHES) THEN
              FILEOBJ%TIME_OLD(FILEIND) = FILEOBJ%TIME_NEW(FILEIND)
              FILEOBJ%REC_OLD(FILEIND)  = FILEOBJ%REC_NEW(FILEIND)
              DO I=1,N
                FILEOBJ%DATA_OLD%ADR(FILEIND)%P%R(I) =
     &            FILEOBJ%DATA_NEW%ADR(FILEIND)%P%R(I)
              ENDDO
            ENDIF
            RES2=>FILEOBJ%DATA_NEW%ADR(FILEIND)%P%R

            CALL FIND_VARIABLE_GET_DATA(FILEOBJ,VAR_NAME,
     &       RECORD2,RES2,N)
            ! UPDATA DATA SUCH THAT RELOADING IS NOT NEEDED
            !(note that due to the pointer, res2 is already in data new
            FILEOBJ%TIME_NEW(FILEIND)= TIME2
            FILEOBJ%REC_NEW(FILEIND) = RECORD2
          ENDIF
          !time interpolation
          IF (TIME_MATCHES) THEN
          ! copy existing data
            DO I=1,N
              RES(I)= FILEOBJ%DATA_NEW%ADR(FILEIND)%P%R(I)
            ENDDO
          ELSE
          !reload first data if needed
            RECORD1 = RECORD2-1
            UPDATE_DATA = (FILEOBJ%REC_OLD(FILEIND).NE.RECORD1)
            IF (UPDATE_DATA) THEN
              CALL FIND_VARIABLE_GET_DATA(FILEOBJ,VAR_NAME,
     &         RECORD1,FILEOBJ%DATA_OLD%ADR(FILEIND)%P%R,N)
              CALL GET_DATA_TIME(FFORMAT,FID,RECORD1,TIME1,IERR)
              FILEOBJ%REC_OLD(FILEIND)  = RECORD1
              FILEOBJ%TIME_OLD(FILEIND) = TIME1
            ENDIF
          !time interpolation
            COEF=(TIME_FULL-TIME1)/(TIME2-TIME1)
            COEF2 = 1.0D0-COEF
            DO I=1,N
              RES(I)=COEF*FILEOBJ%DATA_NEW%ADR(FILEIND)%P%R(I) +
     &           COEF2*FILEOBJ%DATA_OLD%ADR(FILEIND)%P%R(I)
            ENDDO
          ENDIF


        ELSE ! present fileobj
!----------------------------------------------------------------------

          ! find the correct record
          DO WHILE ((TIME1.LT.TIME_FULL).AND.
     &         (ABS(TIME1-TIME_FULL).GT.EPS) )
            RECORD1 = RECORD1 + 1
            CALL GET_DATA_TIME(FFORMAT,FID,RECORD1,TIME1,IERR)
            TIME1 = TIME1+OFFSET_FILE
            CALL CHECK_CALL(IERR,'FIND_VARIABLE:GET_DATA_TIME:REC1')
          ENDDO
!         If the time is on the file return the value for that record
!         otherwise we interpolate between the two time step
          TIME_MATCHES  = ABS(TIME1-TIME_FULL).LE.EPS
          IF(TIME_MATCHES) THEN
            CALL GET_DATA_VALUE(FFORMAT,FID,RECORD1,VAR_NAME,RES,N,IERR)
            CALL CHECK_CALL(IERR,'FIND_VARIABLE:GET_DATA_VALUE:REC1')
          ELSE
!           Get the time and values for the record before and after time
            RECORD2 = RECORD1
            RECORD1 = RECORD1 -1
            CALL GET_DATA_TIME(FFORMAT,FID,RECORD1,TIME1,IERR)
            CALL CHECK_CALL(IERR,'FIND_VARIABLE:GET_DATA_TIME:REC1')
            CALL GET_DATA_TIME(FFORMAT,FID,RECORD2,TIME2,IERR)
            TIME1 = TIME1+OFFSET_FILE
            TIME2 = TIME2+OFFSET_FILE
            CALL CHECK_CALL(IERR,'FIND_VARIABLE:GET_DATA_TIME:REC2')
!           Get the value for each time step
            CALL GET_DATA_VALUE(FFORMAT,FID,RECORD1,VAR_NAME,RES,N,IERR)
            CALL CHECK_CALL(IERR,'FIND_VARIABLE:GET_DATA_VALUE:REC1')
            ALLOCATE(RES2(N),STAT=IERR)
            CALL CHECK_ALLOCATE(IERR,'FIND_VARIABLE:RES2')
            CALL GET_DATA_VALUE(FFORMAT,FID,RECORD2,VAR_NAME,RES2,N,
     &       IERR)
            CALL CHECK_CALL(IERR,'FIND_VARIABLE:GET_DATA_VALUE:REC1')
!
!           Interpolates in time
            COEF=(TIME_FULL-TIME1)/(TIME2-TIME1)
!
            DO I=1,N
              RES(I)=(RES2(I)-RES(I))*COEF+RES(I)
            ENDDO
            DEALLOCATE(RES2)
          ENDIF
        ENDIF
!----------------------------------------------------------------------
!
      ELSE ! present time
        CALL GET_DATA_NTIMESTEP(FFORMAT,FID,NTIMESTEP,IERR)
        CALL CHECK_CALL(IERR, 'READ_DATA:GET_DATA_NTIMESTEP')
        ! Check if record was given if not 0 is taken
        IF (PRESENT(RECORD)) THEN
          ! Taking last time step
          IF(RECORD.EQ.-1) THEN
            RRECORD = NTIMESTEP - 1
          ELSE
            RRECORD = RECORD
          ENDIF
        ELSE
          RRECORD = 0
        ENDIF
        ! WE CHECK IF THE RECORD IS IN THE FILE BY GETTING THE NUMBER OF
        ! TIMESTEPS AND CHECKING THAT THE RECORD IS INDEED
        ! BETWEEN 0 AND NTIMESTEP - 1
        IF((RRECORD.LT.0).OR.(RRECORD.GE.NTIMESTEP)) THEN
          IERR = HERMES_RECORD_UNKNOWN_ERR
          RETURN
        ENDIF
        ! CHECKING THAT THE VARIABLE IS INDEED IN THE FILE
        !  BY LOOPING ON THE LIST OF VARIABLE
        !imdc-abr: very weird that it is only checked if there is no time given.
        ! maybe  this should be changed
        CALL GET_DATA_NVAR(FFORMAT,FID,NVAR,IERR)
        CALL CHECK_CALL(IERR, 'FIND_VARIABLE:GET_DATA_NVAR')
        ALLOCATE(VAR_LIST(NVAR),STAT=IERR)
        ALLOCATE(UNIT_LIST(NVAR),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR, 'VAR_LIST')
        CALL GET_DATA_VAR_LIST(FFORMAT,FID,NVAR,VAR_LIST,
     &                         UNIT_LIST,IERR)
        CALL CHECK_CALL(IERR, 'FIND_VARIABLE:GET_DATA_VAR_LIST')
        I=1
        DO WHILE(I.LE.NVAR)
          IF (VAR_LIST(I).EQ.VAR_NAME) EXIT
          I = I +1
        ENDDO
        IF(I.EQ.NVAR+1) THEN
          IERR = HERMES_VAR_UNKNOWN_ERR
          RETURN
        ENDIF
        DEALLOCATE(VAR_LIST)
        DEALLOCATE(UNIT_LIST)

        ! Getting the data value by record number
!
        ! If asked for giving the time value associated with the record
        IF(PRESENT(TIME_RECORD)) THEN
          CALL GET_DATA_TIME(FFORMAT,FID,RRECORD,TIME_RECORD,IERR)
          IF(IERR.NE.0) THEN
            WRITE(LU,*) 'ERROR WHILE READING TIME VALUE ',
     &                  'FOR RECORD:',RRECORD
            CALL PLANTE(1)
            STOP
          ENDIF
        ENDIF
        CALL GET_DATA_VALUE(FFORMAT,FID,RRECORD,VAR_NAME,RES,
     &                      N,IERR)
        IF(IERR.NE.0) THEN
          WRITE(LU,*) 'ERROR WHILE READING VALUE ',
     &                'FOR VARIABLE:',VAR_NAME,
     &                'FOR RECORD:',RRECORD
          CALL PLANTE(1)
          STOP
        ENDIF
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE

