!> @brief Module containing a subroutine used to get the value for each
!!	  point of a given variable, along with helper subroutines.
      MODULE MOD_FIND_VARIABLE
!
      USE BIEF_DEF
      USE INTERFACE_HERMES
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE

      PRIVATE
      PUBLIC FIND_VARIABLE,FIND_VARIABLE_CLEAN
!
!=======================================================================
!
      CONTAINS
!
!=======================================================================
!
!> @brief Returns the value for each point of a given variable,
!!        for a given time or a given record.
!!
!! @details
!! This subroutine can interpolate from two time steps
!! if the time does not exist in the file with an accuracy of EPS.
!!
!! If no optional parameter is given, the last record is chosen.
!!
!! It is possible to use this routine to read data on a different
!! mesh. These data are then interpolated automatically using
!! linear interpolation. For nodes that are outside the data mesh,
!! nearest neighbour interpolation is used.
!! In order to use this functionality, one needs to add the
!! optional input arguments FILEOBJ and MESH. Note that this works
!! only for variables that change in time.
!!
!! In the default version, find_variable reads the data at the
!! time step before and after the requested time each time it is
!! called.
!! This can lead to very large IO making calculation inefficient.
!! There is the option to store the data being read, such that IO
!! is only performed when the requested time is past the lat read
!! time step.
!! In order for this to work, one needs to add the optional input
!! argument FILEOBJ.
!!
!! Accepted formats so far: 'SERAFIN ', 'SERAFIND', 'MED     '
!!
!! @param[in]     FFORMAT     Format of the file
!! @param[in]     FID         File logical unit
!! @param[in]     VAR_NAME    Variable for which we need the value
!! @param[in,out] RES         Value for each point at time step record
!!                            for the variable VAR_NAME
!! @param[in]     N           Expected size of RES
!! @param[in,out] IERR        0 if no error during the execution
!! @param[in]     TIME        Time to interpolate from the file
!! @param[in]     EPS_TIME    Epsilon to determine if two times are equal
!!                            If not present, considered to be 0.d0
!! @param[in]     RECORD      Record of results in the file that should be
!!                            taken; RECORD = -1 takes the last record
!! @param[in,out] TIME_RECORD Time of the record that has been chosen
!! @param[in]     OFFSET      Offset for time
!! @param[in,out] FILEOBJ     The file object, used to store data temporarily
!! @param[in]     MESH        Mesh at which the data should be interpolated
      SUBROUTINE FIND_VARIABLE
     &(FFORMAT,FID,VAR_NAME,RES,N,IERR,TIME,EPS_TIME,RECORD,
     & TIME_RECORD,OFFSET,FILEOBJ,MESH)
!
      USE BIEF, ONLY : DATE_MJD2SEC, BIEF_FILE, BIEF_MESH
      USE INTERFACE_HERMES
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
      INTEGER RECORD1,RECORD2,NTIMESTEP,I,RRECORD,NVAR,FILEIND
      DOUBLE PRECISION TIME1,TIME2,COEF,COEF2,EPS
      DOUBLE PRECISION TEL_OFFSET1,OFFSET_FILE,TIME_FULL
      DOUBLE PRECISION, POINTER :: RES2(:)
      CHARACTER(LEN=16), ALLOCATABLE :: VAR_LIST(:),UNIT_LIST(:)
      INTEGER, DIMENSION(6) :: DATE
      LOGICAL TIME_MATCHES,UPDATE_DATA,GET_TIME_LIMS
!
!-----------------------------------------------------------------------
!
      IF(PRESENT(OFFSET)) THEN
        TEL_OFFSET1 = OFFSET
      ELSE
        TEL_OFFSET1 = 0.D0
      ENDIF

      IF(PRESENT(TIME)) THEN
!
!       TIME ASKED
!
!       EPSILON TO BE CONSIDERED
        IF(PRESENT(EPS_TIME)) THEN
          EPS=EPS_TIME
        ELSE
          EPS=0.D0
        ENDIF

        IF(PRESENT(FILEOBJ)) THEN
          IF(.NOT.FILEOBJ%IS_INITIALIZED) THEN
            IF(PRESENT(MESH)) THEN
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
        IF(TEL_OFFSET1.GE.1.D-16) THEN
          CALL GET_MESH_DATE(FFORMAT, FID, DATE, IERR)
          IF(ANY(DATE.NE.0)) THEN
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
        IF(GET_TIME_LIMS) THEN
          RECORD1 = 0
          RECORD2 = NTIMESTEP-1
          CALL GET_DATA_TIME(FFORMAT,FID,RECORD1,TIME1,IERR)
          CALL CHECK_CALL(IERR,'FIND_VARIABLE:GET_DATA_TIME:REC1')
          CALL GET_DATA_TIME(FFORMAT,FID,RECORD2,TIME2,IERR)
          CALL CHECK_CALL(IERR,'FIND_VARIABLE:GET_DATA_TIME:REC2')
          TIME1 = TIME1+OFFSET_FILE
          TIME2 = TIME2+OFFSET_FILE
          !store time limits
          IF(PRESENT(FILEOBJ)) THEN
            FILEOBJ%TIME_FIRST = TIME1
            FILEOBJ%TIME_LAST  = TIME2
            FILEOBJ%REC_NEW(FILEIND)  = -1
            FILEOBJ%TIME_NEW(FILEIND) = -HUGE(0.D0)
          ENDIF
        ELSE
        ! in this case the file limits are in file_obj
          IF(PRESENT(FILEOBJ)) THEN
            TIME1 = FILEOBJ%TIME_FIRST
            TIME2 = FILEOBJ%TIME_LAST
          ELSE
          !this should newer happen
            WRITE(LU,*) 'SOMETHING IS SERIOUSLY WRONG'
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
        IF(PRESENT(FILEOBJ)) THEN
          !find the correct record
          RECORD1 = FILEOBJ%REC_OLD( FILEIND)
          RECORD2 = FILEOBJ%REC_NEW( FILEIND)
          TIME1   = FILEOBJ%TIME_OLD(FILEIND)
          TIME2   = FILEOBJ%TIME_NEW(FILEIND)

          DO WHILE ((TIME2.LT.TIME_FULL).AND.
     &             (ABS(TIME2-TIME_FULL).GT.EPS))
            RECORD2 = RECORD2 + 1
            TIME1 = TIME2
            CALL GET_DATA_TIME(FFORMAT,FID,RECORD2,TIME2,IERR)
            TIME2 = TIME2+OFFSET_FILE
            CALL CHECK_CALL(IERR,'FIND_VARIABLE:GET_DATA_TIME:REC2')
          ENDDO

          !find out which update is needed
          TIME_MATCHES = ABS(TIME2-TIME_FULL).LE.EPS
          UPDATE_DATA = FILEOBJ%REC_NEW(FILEIND).NE.RECORD2

          IF(UPDATE_DATA) THEN
            ! copy new data to old data
            IF(.NOT.TIME_MATCHES) THEN
              FILEOBJ%TIME_OLD(FILEIND) = FILEOBJ%TIME_NEW(FILEIND)
              FILEOBJ%REC_OLD(FILEIND)  = FILEOBJ%REC_NEW(FILEIND)
              DO I=1,N
                FILEOBJ%DATA_OLD%ADR(FILEIND)%P%R(I) =
     &          FILEOBJ%DATA_NEW%ADR(FILEIND)%P%R(I)
              ENDDO
            ENDIF
            RES2=>FILEOBJ%DATA_NEW%ADR(FILEIND)%P%R

            CALL FIND_VARIABLE_GET_DATA(FILEOBJ,VAR_NAME,RECORD2,RES2,N)
            ! UPDATA DATA SUCH THAT RELOADING IS NOT NEEDED
            !(note that due to the pointer, res2 is already in data new
            FILEOBJ%TIME_NEW(FILEIND) = TIME2
            FILEOBJ%REC_NEW(FILEIND)  = RECORD2
          ENDIF
          !time interpolation
          IF(TIME_MATCHES) THEN
          ! copy existing data
            DO I=1,N
              RES(I)= FILEOBJ%DATA_NEW%ADR(FILEIND)%P%R(I)
            ENDDO
          ELSE
          !reload first data if needed
            RECORD1 = RECORD2-1
            UPDATE_DATA = FILEOBJ%REC_OLD(FILEIND).NE.RECORD1
            IF(UPDATE_DATA) THEN
              CALL FIND_VARIABLE_GET_DATA(FILEOBJ,VAR_NAME,RECORD1,
     &             FILEOBJ%DATA_OLD%ADR(FILEIND)%P%R,N)
              CALL GET_DATA_TIME(FFORMAT,FID,RECORD1,TIME1,IERR)
              FILEOBJ%REC_OLD(FILEIND)  = RECORD1
              FILEOBJ%TIME_OLD(FILEIND) = TIME1
            ENDIF
          !time interpolation
            COEF=(TIME_FULL-TIME1)/(TIME2-TIME1)
            COEF2 = 1.D0-COEF
            DO I=1,N
              RES(I) = COEF*FILEOBJ%DATA_NEW%ADR(FILEIND)%P%R(I)
     &              + COEF2*FILEOBJ%DATA_OLD%ADR(FILEIND)%P%R(I)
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
     &                          IERR)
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
!-----------------------------------------------------------------------
!
      ELSE ! present time
        CALL GET_DATA_NTIMESTEP(FFORMAT,FID,NTIMESTEP,IERR)
        CALL CHECK_CALL(IERR, 'READ_DATA:GET_DATA_NTIMESTEP')
        ! Check if record was given if not 0 is taken
        IF(PRESENT(RECORD)) THEN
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
        ! ABR: very weird that it is only checked if there is no time given.
        ! maybe this should be changed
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
          IF(VAR_LIST(I).EQ.VAR_NAME) EXIT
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
!
!=======================================================================
!
!> @brief Prepares everything for find variable
!!
!! @param[in,out] FILEOBJ    The file object, used to store data temporarily
!! @param[in]     MESH       Mesh to which the data should be interpolated
!! @param[in]     INIT_TMPIN Initialize temporary data objects
      SUBROUTINE FIND_VARIABLE_PREPARE
     &(FILEOBJ,MESH,INIT_TMPIN)
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_FILE), INTENT(INOUT)        :: FILEOBJ
      TYPE(BIEF_MESH), INTENT(IN), OPTIONAL :: MESH
      LOGICAL,         INTENT(IN), OPTIONAL :: INIT_TMPIN
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IERR,I
      INTEGER, PARAMETER :: MAXBLOCK = 256
      LOGICAL INIT_TMP
!
!-----------------------------------------------------------------------
!
      IF(PRESENT(INIT_TMPIN)) THEN
        INIT_TMP = INIT_TMPIN
      ELSE
        INIT_TMP = .TRUE.
      ENDIF

      !ALLOCATE INTERPOLATION DATA ON FIRST CALL

      FILEOBJ%IS_INITIALIZED = .TRUE.
      IF(INIT_TMP) THEN
        ALLOCATE(FILEOBJ%REC_OLD(MAXVAR_INTERP),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'REC_OLD')
        FILEOBJ%REC_OLD = -1
        ALLOCATE(FILEOBJ%REC_NEW(MAXVAR_INTERP),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'REC_NEW')
        FILEOBJ%REC_NEW = -1
        ALLOCATE(FILEOBJ%TIME_OLD(MAXVAR_INTERP),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'TIME_OLD')
        FILEOBJ%TIME_OLD = -HUGE(1.D0)
        ALLOCATE(FILEOBJ%TIME_NEW(MAXVAR_INTERP),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'TIME_NEW')
        FILEOBJ%TIME_NEW = -HUGE(1.D0)
      ENDIF
      ALLOCATE(FILEOBJ%VARNAME(MAXVAR_INTERP),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'VARNAME')
      DO I=1,MAXVAR_INTERP
        FILEOBJ%VARNAME(I) = '                '
      ENDDO
      IF(INIT_TMP) THEN
        FILEOBJ%DATA_OLD%MAXBLOCK = MAXBLOCK
        IF(.NOT.ASSOCIATED(FILEOBJ%DATA_OLD%ADR)) THEN
          ALLOCATE(FILEOBJ%DATA_OLD%ADR(MAXBLOCK),STAT=IERR)
          CALL CHECK_ALLOCATE(IERR,'DATA_OLD')
          DO I=1,MAXBLOCK
            NULLIFY(FILEOBJ%DATA_OLD%ADR(I)%P)
          ENDDO
        ENDIF
        FILEOBJ%DATA_NEW%MAXBLOCK = MAXBLOCK
        IF(.NOT.ASSOCIATED(FILEOBJ%DATA_NEW%ADR)) THEN
          ALLOCATE(FILEOBJ%DATA_NEW%ADR(MAXBLOCK),STAT=IERR)
          CALL CHECK_ALLOCATE(IERR,'DATA_NEW')
          DO I=1,MAXBLOCK
            NULLIFY(FILEOBJ%DATA_NEW%ADR(I)%P)
          ENDDO
        ENDIF
      ENDIF

      IF(PRESENT(MESH)) THEN
        CALL FIND_VARIABLE_INTERPW(FILEOBJ,MESH)
      ELSE
        FILEOBJ%INTERP = .FALSE.
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE
!
!=======================================================================
!
!> @brief Determines weight factors for spatial interpolation
!!        These are for each point on the mesh (with size mesh%npoin)
!!        interpolated from fileobj (on a different mesh: fileobj%mesh)
!!
!! @param[in,out] FILEOBJ  The file object in which the data is stored
!! @param[in]     MESH     The mesh to which data is interpolated

      SUBROUTINE FIND_VARIABLE_INTERPW
     &(FILEOBJ,MESH)

      USE INTERP_TRI, ONLY : INTERP_POINT_PREPARE,INTERPDATA
      USE INTERFACE_PARALLEL, ONLY : P_MAX
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE (BIEF_FILE), INTENT(INOUT) :: FILEOBJ
      TYPE (BIEF_MESH), INTENT(IN)    :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,J,JMIN,NPLAN,IERR,TYP_ELEM,NELEM,NPOIN,NDP

      INTEGER, ALLOCATABLE :: TMPIKLE(:)
      LOGICAL, ALLOCATABLE, TARGET :: MASKARR(:)
      DOUBLE PRECISION MAXDIST,TMPDIST,MINDIST
      DOUBLE PRECISION, PARAMETER :: EPS = 1.D-6

      TYPE (INTERPDATA) INVAR
      TYPE (BIEF_MESH)  TMPMESH

      !Information on spatial projection system
      !For now, only cartesian.
      !In principle, it seems possible to allow spherical in a later stage

      CHARACTER(LEN=6), PARAMETER :: MODNAME = 'FINVAR'
      INTEGER, PARAMETER :: PROTYP = 0
      LOGICAL, PARAMETER :: SPHERI = .FALSE.
!
!-----------------------------------------------------------------------
!
      !Set constants
      NPOIN = MESH%NPOIN
      !See whether to use a different mesh
      TYP_ELEM = TRIANGLE_ELT_TYPE
      CALL GET_MESH_NPOIN_PER_ELEMENT(FILEOBJ%FMT,FILEOBJ%LU,TYP_ELEM,
     &                                NDP,IERR)
      CALL CHECK_CALL(IERR,"FIND_VARIABLE:GET_MESH_NPOIN_PER_ELEMENT")
      CALL GET_MESH_NPOIN(FILEOBJ%FMT,FILEOBJ%LU,TYP_ELEM,FILEOBJ%NPOIN,
     &                    IERR)
      CALL CHECK_CALL(IERR,"FIND_VARIABLE_INTERPW:GET_MESH_NPOIN")
        IF(NDP.NE.3) THEN
          WRITE(LU,*) FILEOBJ%TELNAME,
     &       ': MUST BE TRIANGULAR, WITH 3 POINTS. NDP IS NOW',NDP
          CALL PLANTE(1)
        ENDIF

      !Allocate data
      FILEOBJ%INTERP = .TRUE.

      ALLOCATE(TMPMESH%NPOIN,STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'FIND_VARIABLE_INTERPW:NPOIN')
      ALLOCATE(TMPMESH%NELEM,STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'FIND_VARIABLE_INTERPW:NELEM')

      TMPMESH%NPOIN = FILEOBJ%NPOIN

      !Check that the mesh is 2d
      CALL GET_MESH_NPLAN(FILEOBJ%FMT,FILEOBJ%LU,NPLAN,IERR)
      CALL CHECK_CALL(IERR,"FIND_VARIABLE_INTERPW:GET_MESH_NPLAN")
      IF(NPLAN.GT.1) THEN
        WRITE(LU,*) 'DIFFERENT MESH IN FIND_VARIABLE ONLY FOR 2D MESH'
        CALL PLANTE(1)
      ENDIF

      !Get number of data
      CALL GET_MESH_NELEM(FILEOBJ%FMT,FILEOBJ%LU,TYP_ELEM,NELEM,IERR)
      TMPMESH%NELEM = NELEM
      CALL CHECK_CALL(IERR,"FIND_VARIABLE_INTERPW:GET_MESH_NELEM")

      !Read x and y coordinates in the new mesh
      !First allocate data for mesh
      ALLOCATE(TMPMESH%X,STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'FIND_VARIABLE_INTERPW:X')
      NULLIFY(TMPMESH%X%R)
      ALLOCATE(TMPMESH%Y,STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'FIND_VARIABLE_INTERPW:Y')
      NULLIFY(TMPMESH%Y%R)
      ALLOCATE(TMPMESH%IKLE,STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'FIND_VARIABLE_INTERPW:IKLE')
      NULLIFY(TMPMESH%IKLE%I)

      !Note, we cannot use bief_allvec here, because then we need the mesh,
      !which we do not have yet
      ALLOCATE(TMPMESH%X%R(TMPMESH%NPOIN),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'FIND_VARIABLE_INTERPW:TMPMESH%X')
      ALLOCATE(TMPMESH%Y%R(TMPMESH%NPOIN),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'FIND_VARIABLE_INTERPW:TMPMESH%Y')
      ALLOCATE(TMPMESH%IKLE%I(NELEM*NDP),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'FIND_VARIABLE_INTERPW:TMPMESH%IKLE')

      !Read x, y and ikle
      CALL GET_MESH_COORD(FILEOBJ%FMT,FILEOBJ%LU,1,2,TMPMESH%NPOIN,
     &                    TMPMESH%X%R,IERR)
      CALL CHECK_CALL(IERR,"FIND_VARIABLE_INTERPW:GET_MESH_COORD:X")
      CALL GET_MESH_COORD(FILEOBJ%FMT,FILEOBJ%LU,2,2,TMPMESH%NPOIN,
     &                    TMPMESH%Y%R,IERR)
      CALL CHECK_CALL(IERR,"FIND_VARIABLE_INTERPW:GET_MESH_COORD:Y")

      !Check whether interpolation is needed
      IF(TMPMESH%NPOIN.EQ.MESH%NPOIN) THEN
        ! Get the distance between all nodes
        MAXDIST = 0.D0
        DO I=1,MESH%NPOIN
          TMPDIST = (TMPMESH%X%R(I)-MESH%X%R(I))**2
     &            + (TMPMESH%Y%R(I)-MESH%Y%R(I))**2
          MAXDIST = MAX(MAXDIST,TMPDIST)
        ENDDO
      ELSE
        MAXDIST = HUGE(0.D0)
      ENDIF
      IF(NCSIZE.GT.1) MAXDIST = P_MAX(MAXDIST)

      !No interpolaton needed
      IF(MAXDIST.LT.EPS) THEN
        FILEOBJ%INTERP = .FALSE.
        !Clean memory
        DEALLOCATE(TMPMESH%NPOIN,STAT=IERR)
        CALL CHECK_CALL(IERR,'FIND_VARIABLE_INTERPW:DEALLOCATE:NPOIN')
        DEALLOCATE(TMPMESH%NELEM,STAT=IERR)
        CALL CHECK_CALL(IERR,'FIND_VARIABLE_INTERPW:DEALLOCATE:NELEM')
        DEALLOCATE(TMPMESH%X%R,STAT=IERR)
        CALL CHECK_CALL(IERR,'FIND_VARIABLE_INTERPW:DEALLOCATE:X')
        DEALLOCATE(TMPMESH%Y%R,STAT=IERR)
        CALL CHECK_CALL(IERR,'FIND_VARIABLE_INTERPW:DEALLOCATE:Y')
        RETURN
      ENDIF

      !Allocate weights for interpolation
      ALLOCATE(FILEOBJ%WTS(NPOIN,3),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'FIND_VARIABLE_INTERPW:WTS')
      FILEOBJ%WTS = 0.D0
      ALLOCATE(FILEOBJ%INDEX(NPOIN,3),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'FIND_VARIABLE_INTERPW:INDEX')
      FILEOBJ%INDEX = 0
      ALLOCATE(MASKARR(NPOIN),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'FIND_VARIABLE_INTERPW:MASKARR')

      ALLOCATE(FILEOBJ%TMP(FILEOBJ%NPOIN),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'FIND_VARIABLE_INTERPW:FILEOBJ%TMP')

      INVAR%WEIGHTS=>FILEOBJ%WTS
      INVAR%POINTLIST=>FILEOBJ%INDEX
      INVAR%MASKARR=>MASKARR

      !Allocate and read ikle
      ALLOCATE(TMPIKLE(NELEM*NDP),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'FIND_VARIABLE_INTERPW:TMPIKLE')

      CALL GET_MESH_CONNECTIVITY(FILEOBJ%FMT,FILEOBJ%LU,TYP_ELEM,
     &                           TMPIKLE,NELEM,NDP,IERR)
      CALL CHECK_CALL(IERR,"FIND_VARIABLE:GET_MESH_CONNECTIVITY")

      DO I=1,NELEM
        TMPMESH%IKLE%I(I)         = TMPIKLE(3*(I-1)+1)
        TMPMESH%IKLE%I(I+NELEM)   = TMPIKLE(3*(I-1)+2)
        TMPMESH%IKLE%I(I+2*NELEM) = TMPIKLE(3*(I-1)+3)
      ENDDO
      DEALLOCATE(TMPIKLE)

      !Make weights for linear interpolation
      CALL INTERP_POINT_PREPARE(MESH%X%R,MESH%Y%R,NPOIN,INVAR,1,TMPMESH,
     &                          MODNAME,PROTYP,SPHERI)

      !Use nearest neighbour for points that are not found
      IF(ANY(INVAR%POINTLIST.EQ.0)) THEN
        DO I=1,MESH%NPOIN
          IF(INVAR%POINTLIST(I,1).EQ.0) THEN
            MINDIST = HUGE(0.D0)
            !Note fileobj is not in parallel
            DO J=1,TMPMESH%NPOIN
              TMPDIST = (MESH%X%R(I)-TMPMESH%X%R(J))**2
     &                + (MESH%Y%R(I)-TMPMESH%Y%R(J))**2
              IF(TMPDIST.LT.MINDIST) THEN
                MINDIST = TMPDIST
                JMIN = J
              ENDIF
            ENDDO
            INVAR%POINTLIST(I,:) = JMIN
            INVAR%WEIGHTS(I,:) =(/1.D0,0.D0,0.D0/)
          ENDIF
        ENDDO
      ENDIF

      DEALLOCATE(MASKARR,STAT=IERR)
      CALL CHECK_CALL(IERR,'FIND_VARIABLE_INTERPW:DEALLOCATE:MASKARR')
      DEALLOCATE(TMPMESH%NPOIN,STAT=IERR)
      CALL CHECK_CALL(IERR,'FIND_VARIABLE_INTERPW:DEALLOCATE:NPOIN')
      DEALLOCATE(TMPMESH%NELEM,STAT=IERR)
      CALL CHECK_CALL(IERR,'FIND_VARIABLE_INTERPW:DEALLOCATE:NELEM')
      DEALLOCATE(TMPMESH%X%R,STAT=IERR)
      CALL CHECK_CALL(IERR,'FIND_VARIABLE_INTERPW:DEALLOCATE:X')
      DEALLOCATE(TMPMESH%Y%R,STAT=IERR)
      CALL CHECK_CALL(IERR,'FIND_VARIABLE_INTERPW:DEALLOCATE:Y')
      DEALLOCATE(TMPMESH%IKLE%I,STAT=IERR)
      CALL CHECK_CALL(IERR,'FIND_VARIABLE_INTERPW:DEALLOCATE:IKLE')

      RETURN

      END SUBROUTINE
!
!=======================================================================
!
!> @brief Allocates arrays used for the interpolation in time
!!        of the read data
!!
!! @param[in,out] FILEOBJ  The file object in which the data is stored
!! @param[in]     NPOIN    The number of points in the mesh
!! @param[in]     VAR_NAME The name of the variable
!! @param[out]    FILEIND  Id of the variable in fileobj used to store data
!!                         for variable called var_name
      SUBROUTINE FIND_VARIABLE_OBJ_PREPARE
     &(FILEOBJ,NPOIN,VAR_NAME,FILEIND)
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE (BIEF_FILE),  INTENT(INOUT) :: FILEOBJ
      INTEGER,  INTENT(IN)             :: NPOIN
      INTEGER,  INTENT(OUT)            :: FILEIND
      CHARACTER(LEN=16), INTENT(IN)    :: VAR_NAME
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,IERR
!
!----------------------------------------------------------------------
!
      !Find the variable in the file object
      FILEIND = 0
      DO I=1,FILEOBJ%NRVAR
        IF(FILEOBJ%VARNAME(I).EQ.VAR_NAME) THEN
          FILEIND = I
          EXIT
        ENDIF
      ENDDO

      ! Variable not yet found. Add to the list
      IF(FILEIND.EQ.0) THEN
        FILEOBJ%NRVAR = FILEOBJ%NRVAR + 1
        FILEIND       = FILEOBJ%NRVAR
        IF(FILEIND.GT.MAXVAR_INTERP) THEN
          WRITE (LU,*) 'TOO MANY VARIABLES IN ',FILEOBJ%TELNAME
          CALL PLANTE(1)
        ENDIF
        FILEOBJ%VARNAME(FILEIND) = VAR_NAME
        !Allocate data in structure. Not sure how to do it using bief_allvec.
        !This is way easier in this case.
        !No problem as long as variable is used as done in here
        ALLOCATE(FILEOBJ%DATA_OLD%ADR(FILEIND)%P,STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,VAR_NAME//'DATA_OLD_P')
        ALLOCATE(FILEOBJ%DATA_OLD%ADR(FILEIND)%P%R(NPOIN),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,VAR_NAME//'DATA_OLD_R')
        ALLOCATE(FILEOBJ%DATA_NEW%ADR(FILEIND)%P,STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,VAR_NAME//'DATA_NEW_P')
        ALLOCATE(FILEOBJ%DATA_NEW%ADR(FILEIND)%P%R(NPOIN),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,VAR_NAME//'DATA_NEW_R')
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE
!
!=======================================================================
!
!> @brief Reads data from a file
!!
!! @param[in,out] FILEOBJ  The file object, used to store the data
!! @param[in]     VAR_NAME Name of the variabkle to read
!! @param[in]     RECORD   Record number of the data to read
!! @param[in,out] RES      The read data
!! @param[in]     NPOIN    Number of points in the mesh
!! @param[out]    IERR_OUT Error code. 0 in case of no error
      SUBROUTINE FIND_VARIABLE_GET_DATA
     &(FILEOBJ,VAR_NAME,RECORD,RES,NPOIN,IERR_OUT)
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE (BIEF_FILE),  INTENT(INOUT) :: FILEOBJ
      INTEGER,  INTENT(IN)             :: NPOIN,RECORD
      CHARACTER(LEN=16), INTENT(IN)    :: VAR_NAME
      DOUBLE PRECISION,  INTENT(INOUT) :: RES(NPOIN)
      INTEGER, OPTIONAL,  INTENT(OUT)  :: IERR_OUT
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER          I,IERR,I1,I2,I3
      DOUBLE PRECISION W1,W2,W3
!
!-----------------------------------------------------------------------
!
      IF(FILEOBJ%INTERP) THEN
        !Read data on temporary mesh
        CALL GET_DATA_VALUE(FILEOBJ%FMT,FILEOBJ%LU,RECORD,VAR_NAME,
     &                     FILEOBJ%TMP,FILEOBJ%NPOIN,IERR)
        CALL CHECK_CALL(IERR,'FIND_VARIABLE_GET_DATA:TMP')
        !Spatial interpolation
        DO I=1,NPOIN
          I1 = FILEOBJ%INDEX(I,1)
          I2 = FILEOBJ%INDEX(I,2)
          I3 = FILEOBJ%INDEX(I,3)
          W1 = FILEOBJ%WTS(I,1)
          W2 = FILEOBJ%WTS(I,2)
          W3 = FILEOBJ%WTS(I,3)
          RES(I) = W1*FILEOBJ%TMP(I1)
     &           + W2*FILEOBJ%TMP(I2)
     &           + W3*FILEOBJ%TMP(I3)
        ENDDO
      ELSE
        !No spatial interpolation. Just read the data
        CALL GET_DATA_VALUE(FILEOBJ%FMT,FILEOBJ%LU,RECORD,VAR_NAME,RES,
     &                      NPOIN,IERR)
        CALL CHECK_CALL(IERR,'FIND_VARIABLE_GET_DATA:REC')
      ENDIF
      !Give the error as output if needed
      IF(PRESENT(IERR_OUT)) THEN
        IERR_OUT=IERR
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE
!
!=======================================================================
!
!> @brief Cleans the memory
!!
!! @param[in,out] FILEOBJ The file object, used to store the data
!! @param[in]     MAXVAR  The maximum number of variables
      SUBROUTINE FIND_VARIABLE_CLEAN
     &(FILEOBJ,MAXVAR)
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: MAXVAR
      TYPE (BIEF_FILE), INTENT(INOUT) :: FILEOBJ(MAXVAR)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,IERR,IVAR
!
!-----------------------------------------------------------------------
!
      DO I=1,MAXVAR
        IF(FILEOBJ(I)%IS_INITIALIZED) THEN
          DEALLOCATE(FILEOBJ(I)%REC_OLD,STAT=IERR)
          CALL CHECK_CALL(IERR,'REC_OLD')
          DEALLOCATE(FILEOBJ(I)%REC_NEW,STAT=IERR)
          CALL CHECK_CALL(IERR,'REC_NEW')
          DEALLOCATE(FILEOBJ(I)%TIME_OLD,STAT=IERR)
          CALL CHECK_CALL(IERR,'TIME_OLD')
          DEALLOCATE(FILEOBJ(I)%TIME_NEW,STAT=IERR)
          CALL CHECK_CALL(IERR,'TIME_NEW')
          DEALLOCATE(FILEOBJ(I)%VARNAME,STAT=IERR)
          FILEOBJ(I)%IS_INITIALIZED = .FALSE.
          DO IVAR=1,FILEOBJ(I)%NRVAR
            DEALLOCATE(FILEOBJ(I)%DATA_OLD%ADR(IVAR)%P%R,STAT=IERR)
            CALL CHECK_CALL(IERR,'DATA_OLD')
            DEALLOCATE(FILEOBJ(I)%DATA_NEW%ADR(IVAR)%P%R,STAT=IERR)
            CALL CHECK_CALL(IERR,'DATA_NEW')
            DEALLOCATE(FILEOBJ(I)%DATA_OLD%ADR(IVAR)%P,STAT=IERR)
            CALL CHECK_CALL(IERR,'DATA_OLD')
            DEALLOCATE(FILEOBJ(I)%DATA_NEW%ADR(IVAR)%P,STAT=IERR)
            CALL CHECK_CALL(IERR,'DATA_NEW')
          ENDDO
          FILEOBJ(I)%NRVAR = 0
          IF(FILEOBJ(I)%INTERP) THEN
            DEALLOCATE(FILEOBJ(I)%WTS,STAT=IERR)
            CALL CHECK_CALL(IERR,'FIND_VARIABLE:WTS')
            DEALLOCATE(FILEOBJ(I)%INDEX,STAT=IERR)
            CALL CHECK_CALL(IERR,'FIND_VARIABLE:INDEX')
            DEALLOCATE(FILEOBJ(I)%TMP,STAT=IERR)
            CALL CHECK_CALL(IERR,'FIND_VARIABLE:FILEOBJ%TMP')
          ENDIF
          FILEOBJ(I)%INTERP = .FALSE.
        ENDIF
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE
!
!=======================================================================
!
      END MODULE
