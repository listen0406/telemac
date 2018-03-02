      PROGRAM HOMERE_API
      USE API_INTERFACE
      USE API_INSTANCE_SIS
      USE API_INSTANCE_T2D
      USE API_INSTANCE_T3D
      USE API_INSTANCE_ART
      USE API_INSTANCE_WAC
      USE API_RUN_CPL
      USE DECLARATIONS_PARTEL, ONLY : CODE
!
#if defined HAVE_MPI
!
#  if defined HAVE_MPI_MOD
        USE MPI
        IMPLICIT NONE
#  else
        IMPLICIT NONE
        INCLUDE 'mpif.h'
#  endif
#endif
        INTEGER ::  I,J, IERR, ID, IDUM
        INTEGER :: NTIME_STEPS
        CHARACTER(LEN=250) :: GEO_FILE
        CHARACTER(LEN=250) :: CLI_FILE
        CHARACTER(LEN=250) :: RES_FILE
        CHARACTER(LEN=250) :: DUMMY
        CHARACTER(LEN=144) :: CAS_FILE, DICO_FILE
        CHARACTER(LEN=8) :: FFORMAT = 'SERAFIN '
        CHARACTER(LEN=9) :: TEL_MODULE
        CHARACTER(LEN=T2D_VAR_LEN) :: VARNAME
        INTEGER LU,LNG,NPLAN
        INTEGER PARALLEL
        INTEGER RANK,NCSIZE,PMETHOD,VAR_SIZE,COMM
        COMM = 0
        DUMMY = REPEAT(' ',250)
        GEo_FILE = REPEAT(' ',250)
        cli_file = REPEAT(' ',250)
        res_file = REPEAT(' ',250)
        NPLAN = 0

!     OUTPUT FOR WRITING
        LU=6
        ! 1 FOR FRENCH 2 FOR ENGLISH
        LNG=2
        ID = 0
        !READING THE FILES NAMES
        OPEN(UNIT=12,FILE='param_api')
        READ(12,*) TEL_MODULE
        READ(12,'(A)') DICO_FILE
        READ(12,*) CAS_FILE
        READ(12,*) GEO_FILE
        READ(12,*) CLI_FILE
        READ(12,*) PARALLEL
        CLOSE(12)

        PRINT*, "DICO: ",DICO_FILE
        PRINT*, "CAS : ",CAS_FILE
        PRINT*, "GEO : ",GEO_FILE
        PRINT*, "CLI : ",CLI_FILE
        IF(PARALLEL.LE.1) PRINT*,"MPI : SEQUENTIAL RUN"
        IF(PARALLEL.GT.1) PRINT*,"MPI : PARALLEL RUN"
        PRINT*
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
#if defined HAVE_MPI
        IF(PARALLEL.GT.1) THEN
           ! Partitioning method to use 1: metis
           PMETHOD=1
           ! Initialising mpi
           CALL MPI_INIT(IERR)
           ! Getting rank
           CALL MPI_COMM_RANK(MPI_COMM_WORLD,RANK,IERR)
           ! Getting the number of process
           CALL MPI_COMM_SIZE(MPI_COMM_WORLD,NCSIZE,IERR)
           COMM = MPI_COMM_WORLD
           IF(NCSIZE.ne.parallel) then
             write(lu,*) 'Error in number of process '
             write(lu,*) 'In file:',parallel
             write(lu,*) 'From MPI:',ncsize
             call plante(1)
             stop
           endif
           CALL MPI_BARRIER(COMM,IERR)
           CALL GET_SHORT
           CALL SPLIT_GEO
        ENDIF
#else
        RANK = -1
        NCSIZE = 0
#endif
!

        IF(TEL_MODULE(1:9).EQ.'TELEMAC2D') THEN
          CALL RUN_T2D
        ELSE IF (TEL_MODULE(1:9).eq.'TELEMAC3D') THEN
          CALL RUN_T3D
          CALL RUN_T3D
        ELSE IF (TEL_MODULE(1:7).eq.'SISYPHE') THEN
          CALL RUN_SIS
        ELSE IF (TEL_MODULE(1:7).eq.'ARTEMIS') THEN
          CALL RUN_ART
        ELSE IF (TEL_MODULE(1:7).eq.'TOMAWAC') THEN
          CALL RUN_WAC
        ENDIF

#if defined HAVE_MPI
        IF(PARALLEL.GT.1) THEN
          CALL MPI_BARRIER(COMM,IERR)
          CALL MERGE_RES
          CALL MPI_FINALIZE(IERR)
        ENDIF
#endif
        ! Boggus call to compile some functions
        IF(1.EQ.0) THEN
          CALL TRANSFER_GROUP_INFO(GEO_FILE,I,I,I,I,(/1/),1,1,
     &                              .FALSE.,.FALSE.,I)
          CALL GET_DATA_VAR_LIST2(GEO_FILE,I,1,(/''/),(/''/),I)
          CALL EXAMPLE_CPL_T2D_SIS()
        ENDIF
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
        CONTAINS
          ! Get the short name associated with the module
          SUBROUTINE GET_SHORT()
            IF(TEL_MODULE(1:9).EQ.'TELEMAC2D') THEN
              CODE = 'T2D'
            ELSE IF (TEL_MODULE(1:9).eq.'TELEMAC3D') THEN
              CODE = 'T3D'
            ELSE IF (TEL_MODULE(1:7).eq.'SISYPHE') THEN
              CODE = 'SIS'
            ELSE IF (TEL_MODULE(1:7).eq.'ARTEMIS') THEN
              CODE = 'ART'
            ELSE IF (TEL_MODULE(1:7).eq.'TOMAWAC') THEN
              CODE = 'WAC'
            ENDIF
          END SUBROUTINE

          ! Splitting geometry file
          SUBROUTINE SPLIT_GEO
            ! The partitioning is done sequentially
            IF(RANK.EQ.0) THEN
             ! PARITIONING THE GEOMETRY FILE
               CALL PARTEL(GEO_FILE,CLI_FILE,NCSIZE,PMETHOD,
     &                     FFORMAT,DUMMY,DUMMY,DUMMY)

               ! Additional serafin/med files
!              CALL PARRES(GEO_FILE,PRE_FILE,
!    &                     NCSIZE,'SERAFIN ','SERAFIN ')
            ENDIF
          END SUBROUTINE

          ! Merging result file
          SUBROUTINE MERGE_RES
            ! Mergin step
            IF(RANK.EQ.0) THEN
              CALL GRETEL_AUTOP(GEO_FILE,FFORMAT,CLI_FILE,RES_FILE,
     &                          FFORMAT, NCSIZE, NPLAN)
            ENDIF
          END SUBROUTINE

          ! Run a telemac2d job
          SUBROUTINE RUN_T2D
            CALL RUN_SET_CONFIG_T2D(ID,LU,LNG,COMM,IERR)
            CALL CHECK_CALL(IERR,'RUN_SET_CONFIG_T2D')

            CALL RUN_READ_CASE_T2D(ID,CAS_FILE,DICO_FILE,IERR)
            CALL CHECK_CALL(IERR,'RUN_READ_CASE_T2D')
            ! Get the name of the result file
            VARNAME = 'MODEL.RESULTFILE'
            CALL GET_STRING_T2D(ID, VARNAME, RES_FILE,
     &                           144, 0, 0, IERR)
            CALL CHECK_CALL(IERR,'GET_STRING_T2D')

            CALL RUN_ALLOCATION_T2D(ID,IERR)
            CALL CHECK_CALL(IERR,'RUN_ALLOCATION_T2D')

            CALL RUN_INIT_T2D(ID,IERR)
            CALL CHECK_CALL(IERR,'RUN_INIT_T2D')

            !Get the number of timesteps
            VARNAME = 'MODEL.NTIMESTEPS'
            CALL GET_INTEGER_T2D(ID, VARNAME, NTIME_STEPS,
     &                           0, 0, 0, IERR)
            CALL CHECK_CALL(IERR,'GET_INTEGER_T2D')
            ! Time loop
            DO I=1,NTIME_STEPS
              CALL RUN_TIMESTEP_T2D(ID,IERR)
              CALL CHECK_CALL(IERR,'RUN_TIMESTEP_T2D')
            ENDDO

            CALL RUN_FINALIZE_T2D(ID,IERR)
            CALL CHECK_CALL(IERR,'RUN_FINALIZE_T2D')
          END SUBROUTINE

          SUBROUTINE RUN_T3D
            CALL RUN_SET_CONFIG_T3D(ID,LU,LNG,COMM,IERR)
            CALL CHECK_CALL(IERR,'RUN_SET_CONFIG_T3D')

            CALL RUN_READ_CASE_T3D(ID,CAS_FILE,DICO_FILE,IERR)
            CALL CHECK_CALL(IERR,'RUN_READ_CASE_T3D')
            ! Get the name of the result file
            VARNAME = 'MODEL.RESULTFILE'
            CALL GET_STRING_T3D(ID, VARNAME, RES_FILE,
     &                           144, 0, 0, IERR)
            CALL CHECK_CALL(IERR,'GET_STRING_T3D')

            CALL RUN_ALLOCATION_T3D(ID,IERR)
            CALL CHECK_CALL(IERR,'RUN_ALLOCATION_T3D')

            CALL RUN_INIT_T3D(ID,IERR)
            CALL CHECK_CALL(IERR,'RUN_INIT_T3D')

            !Get the number of timesteps
            VARNAME = 'MODEL.NTIMESTEPS'
            CALL GET_INTEGER_T3D(ID, VARNAME, NTIME_STEPS,
     &                           0, 0, 0, IERR)
            CALL CHECK_CALL(IERR,'GET_INTEGER_T3D')
            ! Time loop
            DO I=1,NTIME_STEPS
              CALL RUN_TIMESTEP_T3D(ID,IERR)
              CALL CHECK_CALL(IERR,'RUN_TIMESTEP_T3D')
            ENDDO

            CALL RUN_FINALIZE_T3D(ID,IERR)
            CALL CHECK_CALL(IERR,'RUN_FINALIZE_T3D')
          END SUBROUTINE

          SUBROUTINE RUN_SIS
            CALL RUN_SET_CONFIG_SIS(ID,LU,LNG,COMM,IERR)
            CALL CHECK_CALL(IERR,'RUN_SET_CONFIG_SIS')

            CALL RUN_READ_CASE_SIS(ID,'SISYPHE                 ',
     &                 CAS_FILE,DICO_FILE,IERR)
            CALL CHECK_CALL(IERR,'RUN_READ_CASE_SIS')
            ! Get the name of the result file
            VARNAME = 'MODEL.RESULTFILE'
            CALL GET_STRING_SIS(ID, VARNAME, RES_FILE,
     &                           144, 0, 0, IERR)
            CALL CHECK_CALL(IERR,'GET_STRING_SIS')

            CALL RUN_ALLOCATION_SIS(ID,IERR)
            CALL CHECK_CALL(IERR,'RUN_ALLOCATION_SIS')

            CALL RUN_INIT_SIS(ID,IERR)
            CALL CHECK_CALL(IERR,'RUN_INIT_SIS')

            !Get the number of timesteps
            VARNAME = 'MODEL.NTIMESTEPS'
            CALL GET_INTEGER_SIS(ID, VARNAME, NTIME_STEPS,
     &                           0, 0, 0, IERR)
            CALL CHECK_CALL(IERR,'GET_INTEGER_SIS')
            ! Time loop
            DO I=1,NTIME_STEPS
              CALL RUN_TIMESTEP_SIS(ID,IERR)
              CALL CHECK_CALL(IERR,'RUN_TIMESTEP_SIS')
            ENDDO

            CALL RUN_FINALIZE_SIS(ID,IERR)
            CALL CHECK_CALL(IERR,'RUN_FINALIZE_SIS')
          END SUBROUTINE

          SUBROUTINE RUN_ART
            CALL RUN_SET_CONFIG_ART(ID,LU,LNG,COMM,IERR)
            CALL CHECK_CALL(IERR,'RUN_SET_CONFIG_ART')

            CALL RUN_READ_CASE_ART(ID,CAS_FILE,DICO_FILE,IERR)
            CALL CHECK_CALL(IERR,'RUN_READ_CASE_ART')
            ! Get the name of the result file
            VARNAME = 'MODEL.RESULTFILE'
            CALL GET_STRING_ART(ID, VARNAME, RES_FILE,
     &                           144, 0, 0, IERR)
            CALL CHECK_CALL(IERR,'GET_STRING_ART')

            CALL RUN_ALLOCATION_ART(ID,IERR)
            CALL CHECK_CALL(IERR,'RUN_ALLOCATION_ART')

            CALL RUN_INIT_ART(ID,IERR)
            CALL CHECK_CALL(IERR,'RUN_INIT_ART')

            !Get the number of timesteps
            VARNAME = 'MODEL.NTIMESTEPS'
            CALL GET_INTEGER_ART(ID, VARNAME, NTIME_STEPS,
     &                           0, 0, 0, IERR)
            CALL CHECK_CALL(IERR,'GET_INTEGER_ART')
            ! Time loop
            DO I=1,NTIME_STEPS
              CALL RUN_TIMESTEP_ART(ID,IERR)
              CALL CHECK_CALL(IERR,'RUN_TIMESTEP_ART')
            ENDDO

            CALL RUN_FINALIZE_ART(ID,IERR)
            CALL CHECK_CALL(IERR,'RUN_FINALIZE_ART')
          END SUBROUTINE

          SUBROUTINE RUN_WAC
            CALL RUN_SET_CONFIG_WAC(ID,LU,LNG,COMM,IERR)
            CALL CHECK_CALL(IERR,'RUN_SET_CONFIG_WAC')

            CALL RUN_READ_CASE_WAC(ID,CAS_FILE,DICO_FILE,IERR)
            CALL CHECK_CALL(IERR,'RUN_READ_CASE_WAC')
            ! Get the name of the result file
            VARNAME = 'MODEL.RESULTFILE'
            CALL GET_STRING_WAC(ID, VARNAME, RES_FILE,
     &                           144, 0, 0, IERR)
            CALL CHECK_CALL(IERR,'GET_STRING_WAC')

            CALL RUN_ALLOCATION_WAC(ID,IERR)
            CALL CHECK_CALL(IERR,'RUN_ALLOCATION_WAC')

            CALL RUN_INIT_WAC(ID,IERR)
            CALL CHECK_CALL(IERR,'RUN_INIT_WAC')

            !Get the number of timesteps
            VARNAME = 'MODEL.NTIMESTEPS'
            CALL GET_INTEGER_WAC(ID, VARNAME, NTIME_STEPS,
     &                           0, 0, 0, IERR)
            CALL CHECK_CALL(IERR,'GET_INTEGER_WAC')
            ! Time loop
            DO I=1,NTIME_STEPS
              CALL RUN_TIMESTEP_WAC(ID,IERR)
              CALL CHECK_CALL(IERR,'RUN_TIMESTEP_WAC')
            ENDDO

            CALL RUN_FINALIZE_WAC(ID,IERR)
            CALL CHECK_CALL(IERR,'RUN_FINALIZE_WAC')
          END SUBROUTINE
        END PROGRAM HOMERE_API
!                    *******************
                     SUBROUTINE CONDI3DH
!                    *******************
!
!
!***********************************************************************
! TELEMAC3D   V7P3
!***********************************************************************
!
!brief    INITIALISES DEPTH
!
!history  C.-T. PHAM (LNHE)
!+        24/03/2017
!+        V7P3
!+   Creation from not splitted CONDIM
!+   Called by CONDIM
!
!history  C.-T. PHAM (EDF, LNHE)
!+        01/08/2017
!+        V7P3
!+   Change in the number of arguments when calling CONDI_TPXO
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE INTERFACE_TELEMAC3D, EX_CONDI3DH => CONDI3DH
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC3D
      USE TPXO
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!-----------------------------------------------------------------------
!
      INTEGER I
      DOUBLE PRECISION EIKON
!
!-----------------------------------------------------------------------
!
!     INITIALISES H, THE WATER DEPTH
!
      IF(.NOT.SUIT2) THEN
!
      IF(CDTINI(1:10).EQ.'COTE NULLE'.OR.
     &   CDTINI(1:14).EQ.'ZERO ELEVATION') THEN
        CALL OS( 'X=C     ' ,X=H,C=0.D0)
        CALL OV( 'X=X-Y   ' , H%R , Z , Z , 0.D0 , NPOIN2 )
      ELSEIF(CDTINI(1:14).EQ.'COTE CONSTANTE'.OR.
     &       CDTINI(1:18).EQ.'CONSTANT ELEVATION') THEN
        CALL OS( 'X=C     ' ,X=H,C=COTINI)
        CALL OV( 'X=X-Y   ' , H%R , Z , Z , 0.D0 , NPOIN2 )
      ELSEIF(CDTINI(1:13).EQ.'HAUTEUR NULLE'.OR.
     &       CDTINI(1:10).EQ.'ZERO DEPTH') THEN
        CALL OS( 'X=C     ' ,X=H,C=0.D0)
      ELSEIF(CDTINI(1:17).EQ.'HAUTEUR CONSTANTE'.OR.
     &       CDTINI(1:14).EQ.'CONSTANT DEPTH') THEN
        CALL OS( 'X=C     ' ,X=H,C=HAUTIN)
      ELSEIF(CDTINI(1:25).EQ.'ALTIMETRIE SATELLITE TPXO'.OR.
     &       CDTINI(1:24).EQ.'TPXO SATELLITE ALTIMETRY') THEN
        CALL OS('X=-Y    ',X=H,Y=ZF)
        CALL CONDI_TPXO(NPOIN2,MESH2D%NPTFR,MESH2D%NBOR%I,
     &                  X2%R,Y2%R,H%R,U2D%R,V2D%R,
     &                  LIHBOR%I,LIUBOL%I,KENT,KENTU,
     &                  GEOSYST,NUMZONE,T3DL93,LATIT,LONGIT,
     &                  T3D_FILES,T3DBB1,T3DBB2,
     &                  MARDAT,MARTIM,INTMICON,MSL,
     &                  TIDALTYPE,BOUNDARY_COLOUR,ICALHWG)
      ELSEIF(CDTINI(1:13).EQ.'PARTICULIERES'.OR.
     &       CDTINI(1:10).EQ.'PARTICULAR'.OR.
     &       CDTINI(1:07).EQ.'SPECIAL') THEN
!     USER INPUT :
!     PROGRAM HERE SPECIAL INITIAL CONDITIONS ON DEPTH
!
        DO I=1,NPOIN2
          EIKON=(  (X(I)-10.05D0)**2 + (Y(I)-10.05D0)**2 ) / 4.D0
          H%R(I) = 2.4D0 * ( 1.D0 + EXP(-EIKON) )
        ENDDO
!
!     END OF SPECIAL INITIAL CONDITIONS
!     END OF USER INPUT
      ELSE
        IF(LNG.EQ.1) THEN
        WRITE(LU,*) 'CONDI3DH : CONDITION INITIALE NON PREVUE : ',CDTINI
        ENDIF
        IF(LNG.EQ.2) THEN
        WRITE(LU,*) 'CONDI3DH: INITIAL CONDITION UNKNOWN: ',CDTINI
        ENDIF
        CALL PLANTE(1)
        STOP
      ENDIF
      ELSE
        IF(LNG.EQ.1) WRITE(LU,*) 'HAUTEUR LUE DANS LE FICHIER BINAIRE 1'
        IF(LNG.EQ.2) WRITE(LU,*) 'DEPTH IS READ IN THE BINARY FILE 1'
      ENDIF
!
!     CLIPS H
!
      DO I=1,NPOIN2
        H%R(I)=MAX(H%R(I),0.D0)
      ENDDO
!
      CALL OS ('X=Y     ',X=HN,Y=H)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
