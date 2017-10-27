      PROGRAM HOMERE_API
      USE API_INTERFACE
      USE API_INSTANCE_T3D
      USE DECLARATIONS_PARTEL, ONLY : CODE
        IMPLICIT NONE
        INTEGER ::  I,J, IERR, ID_SIS, ID_T3D, IDUM
        INTEGER :: NPOIN,NPTFR,NELEM,NELMAX,CPL_PERIOD
        INTEGER :: NTIME_STEPS_T3D, NTIME_STEPS_SIS
        CHARACTER(LEN=250) :: GEO_FILE,PRE_FILE
        CHARACTER(LEN=250) :: REF_FILE_T3D ! REF_FILE_SIS
        CHARACTER(LEN=250) :: CLI_FILE_T3D !CLI_FILE_SIS
        CHARACTER(LEN=250) :: RES_FILE_T3D ! RES_FILE_SIS
        CHARACTER(LEN=144) :: CAS_FILE_T3D, DICO_FILE_T3D
!       CHARACTER(LEN=144) :: CAS_FILE_SIS, DICO_FILE_SIS
        CHARACTER(LEN=SIS_VAR_LEN) :: VARNAME
        INTEGER LU,LNG,NPLAN,PARALLEL,REFFILE,PREFILE,LIQUIDFILE
        INTEGER RANK,NCSIZE,PMETHOD,VAR_SIZE,COMM
        INTEGER K
        COMM = 0




!     OUTPUT FOR WRITING
        LU=6
        ! 1 FOR FRENCH 2 FOR ENGLISH
        LNG=2
        ID_SIS = 0
        ID_T3D = 0
        !READING THE FILES NAMES
        OPEN(UNIT=12,FILE='param_api')
        READ(12,'(A)') DICO_FILE_T3D
        READ(12,*) CAS_FILE_T3D
        CLOSE(12)

        PRINT*, "DICO T3D : ",DICO_FILE_T3D
        PRINT*, "CAS  T3D : ",CAS_FILE_T3D
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!TELEMAC 3D!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
        CALL RUN_SET_CONFIG_T3D(ID_T3D,LU,LNG,COMM,IERR)

        CALL RUN_READ_CASE_T3D(ID_T3D,CAS_FILE_T3D,DICO_FILE_T3D,IERR)
!
        CALL RUN_ALLOCATION_T3D(ID_T3D,IERR)
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!TIME LOOP!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

        CALL RUN_INIT_T3D(ID_T3D,IERR)
!
!       !Get the number of timesteps
        VARNAME = 'MODEL.NTIMESTEPS'
        CALL GET_INTEGER_T3D(ID_T3D, VARNAME, NTIME_STEPS_T3D,
     &                       0, 0, 0, IERR)
!
       WRITE (*,*) 'NTIMESTEPS', NTIME_STEPS_T3D
       DO I=1,NTIME_STEPS_T3D
          CALL RUN_TIMESTEP_T3D(ID_T3D,IERR)
       ENDDO
!


!!!!!!!!!!!!!!!!!!!!!!!!!!!FINALISATION!!!!!!!!!!!!!!!!!!!!!!!!!!!!
        CALL RUN_FINALIZE_T3D(ID_T3D,IERR)
        CALL P_EXIT
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
        END PROGRAM HOMERE_API
