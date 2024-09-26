!                   ******************
                    MODULE OUT_HISTORY
!                   ******************
!
!***********************************************************************
! BIEF
!***********************************************************************
!
      USE BIEF
      USE INTERPTRI
      USE DECLARATIONS_SPECIAL
!
      IMPLICIT NONE
!
!----------------------------------------------------------------------
!
      ! Definition of data types
      TYPE LOCALDATA
        ! Data on local processor
        INTEGER :: NRCELLLOC
        INTEGER, POINTER, DIMENSION(:) :: STATOUT
        INTEGER, POINTER, DIMENSION(:) :: INDEX
        DOUBLE PRECISION, POINTER, DIMENSION(:) :: X
        DOUBLE PRECISION, POINTER, DIMENSION(:) :: Y
        DOUBLE PRECISION, POINTER, DIMENSION(:) :: DATAARR
      END TYPE

      TYPE TIMECOORDATA
      ! Times and coordinates
        CHARACTER(LEN=100),DIMENSION(:), POINTER :: STATNAME
        INTEGER,          DIMENSION(:), POINTER :: STATOUT
        INTEGER,          DIMENSION(:), POINTER :: INDEX
        DOUBLE PRECISION, DIMENSION(:), POINTER :: XHISTOUT,YHISTOUT
        DOUBLE PRECISION, DIMENSION(:), POINTER :: THISTSTART,THISTEND,DTHIST
        INTEGER :: NRPOINT
        INTEGER :: NRTIME
      END TYPE

      TYPE HISTDATA
        ! Variables for history file
        INTEGER :: HISTSTEP
        CHARACTER(LEN=32), ALLOCATABLE, DIMENSION(:) :: VARNAME
      END TYPE
!
!----------------------------------------------------------------------
!
      TYPE(INTERPDATA), ALLOCATABLE, DIMENSION(:) :: INTDAT
      TYPE(HISTDATA), ALLOCATABLE, DIMENSION(:) :: HISTDAT
      TYPE(TIMECOORDATA), ALLOCATABLE, DIMENSION(:) :: TCDAT
      TYPE(LOCALDATA), ALLOCATABLE, DIMENSION(:) :: LOCDAT

      LOGICAL :: IS_INIT = .FALSE.
      LOGICAL :: IS_CLEAN
      LOGICAL :: YAHIST = .FALSE.

      ! Counter for the number of files to be made
      INTEGER :: NRFILE  = 0
      INTEGER, PARAMETER :: MAXFILE = 10
      CHARACTER(LEN=6), ALLOCATABLE, DIMENSION(:) :: MODULE_LIST

      INTEGER, PARAMETER :: DEBUG = 0
      INTEGER, DIMENSION(:), ALLOCATABLE :: NPOIN_GLB
      PRIVATE

      PUBLIC :: HISTPERIOD,OUTHIST_END,OUTHIST,OUTHIST_PREPARE, &
     &          OUTHIST_INIT,YAHIST

      SAVE

      CONTAINS

!                   *********************
                    SUBROUTINE HISTPERIOD &
!                   *********************
!
      (MODNAME,TIME,LEO)
!
!***********************************************************************
! BIEF
!***********************************************************************
!
!>@brief    Checks whether output needs to be generated
!+
!+
!
!history WA BREUGEM (IMDC)
!+        1-9-2020
!+
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param [in]     MODNAME Name of the calling module
!>@param [in]     TIME    Time of current time step
!>@param [in,out] LEO     Write history file at this time step
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN) :: TIME
      CHARACTER(LEN=6), INTENT(IN) :: MODNAME
      LOGICAL, INTENT(INOUT) :: LEO
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IFILE,ITIME,NRCMP
!
!-----------------------------------------------------------------------
!
      LEO = .FALSE.
      IF(NRFILE.EQ.0) THEN
        RETURN
      ENDIF
      ! Determine how many characters to check. There are two options
      ! 1.) Check all six characters (such that only a specific file is
      ! checked)
      ! 2.) Only the first three characters are checked, in order to
      ! make sure that this works for all output files of a module

      IF(MODNAME(4:6).EQ.'   ') THEN
        NRCMP = 3
      ELSE
        NRCMP = 6
      ENDIF
      DO IFILE=1,NRFILE
        ! Find the right module
        IF(MODULE_LIST(IFILE)(1:NRCMP).EQ.MODNAME(1:NRCMP)) THEN
! Check whether output is needed at the current time step
          DO ITIME=1,TCDAT(IFILE)%NRTIME
            IF(TIME.GE.TCDAT(IFILE)%THISTSTART(ITIME) .AND. &
     &         TIME.LE.TCDAT(IFILE)%THISTEND(ITIME)) THEN
              IF(MOD(NINT(TIME-TCDAT(IFILE)%THISTSTART(ITIME)), &
     &           NINT(TCDAT(IFILE)%DTHIST(ITIME))).EQ.0) THEN
                LEO = .TRUE.
                EXIT
              ENDIF
            ENDIF
          ENDDO
        ENDIF
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE HISTPERIOD

!                   ***********************
                    SUBROUTINE OUTHIST_INIT
!                   ***********************
!
!
!***********************************************************************
! BIEF
!***********************************************************************
!
!>@brief  Initializes the module for history files
!+
!+
!
!history WA BREUGEM (IMDC)
!+      1-9-2020
!+
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IERR
!
!-----------------------------------------------------------------------
!
      ! Check whether the module is already initialized
      IF(IS_INIT) THEN
        RETURN
      ENDIF
      IS_INIT = .TRUE.
      IS_CLEAN = .FALSE.
      NRFILE  = 0

      !Allocate variabels
      ALLOCATE(MODULE_LIST(MAXFILE),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'OUTHIST::MODULE_LIST')

      ! Allocate data types
      ALLOCATE(INTDAT(MAXFILE),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'OUTHIST::INTDAT')
      ALLOCATE(HISTDAT(MAXFILE),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'OUTHIST::HISTDAT')
      ALLOCATE(TCDAT(MAXFILE),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'OUTHIST::TCDAT')
      ALLOCATE(LOCDAT(MAXFILE),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'OUTHIST::LOCDAT')
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE OUTHIST_INIT

!                   ****************************
                    SUBROUTINE OUTHIST_MAKE_FILE &
!                   ****************************
!
      (OUTFILE,MAXVAR,IFILE,SORG,TEXTE,NPOIN,LD,NPLAN,DATE,TIME, &
       X_ORIG,Y_ORIG,IERR,PROTYP,LATIT,LONGIT,KEEP_LONLAT)
!
!***********************************************************************
! BIEF
!***********************************************************************
!
!>@brief
!
!history WA BREUGEM (IMDC)
!+        20/06/2016
!+        V7P1
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param[in]     OUTFILE File structure of output file
!>@param[in]     MAXVAR  Maximum number of output variables
!>@param[in]     IFILE   Number of files to write
!>@param[in]     SORG    Mask which variables to write to the file
!>@param[in]     TEXTE   List of variable names and units
!>@param[in]     NPOIN   Number of points to write to the file
!>@param[in]     LD      Structure with x and y coordinates of the
!                        points to write
!>@param[in]     NPLAN   Number of vertical planes
!>@param[in]     DATE    Reference date of the simulation
!>@param[in]     TIME    Time
!>@param[in]     X_ORIG  X-coordinate of the origin on the mesh
!>@param[in]     Y_ORIG  Y-coordinate of the origin on the mesh
!>@param[in,out] IERR    Error code. Zero means no error
!>@param[in]     PROTYP  Spatial projection type (3: longitude/latitude)
!>@param[in]     LATIT   Latitude of origin point (Mercator conversion)
!>@param[in]     LONGIT  Longitude of origin point (Mercator conversion)
!>@param[in] KEEP_LONLAT If YES and PROTYP = 3, results are written
!                        in longitude/latitude, not Mercator projection
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE INTERFACE_HERMES
      USE DECLARATIONS_PARALLEL
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_FILE),INTENT(IN) :: OUTFILE
      INTEGER, INTENT(IN) :: MAXVAR,NPOIN,NPLAN,IFILE
      LOGICAL, INTENT(IN) :: SORG(MAXVAR)
      CHARACTER(LEN=32),INTENT(IN) :: TEXTE(MAXVAR)
      TYPE(LOCALDATA), INTENT(IN) :: LD
      INTEGER,DIMENSION(3), INTENT(IN) :: DATE,TIME
      INTEGER, INTENT(IN) :: X_ORIG,Y_ORIG
      ! Why is this integer?
      INTEGER, INTENT(INOUT) :: IERR
      INTEGER, INTENT(IN) :: PROTYP
      DOUBLE PRECISION, INTENT(IN) :: LATIT,LONGIT
      LOGICAL, INTENT(IN) :: KEEP_LONLAT
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER , PARAMETER :: TYPEELM = POINT_ELT_TYPE !
      INTEGER,  PARAMETER :: NDP = 1
      INTEGER,  PARAMETER :: NPTIR = 0
      INTEGER , DIMENSION(:), ALLOCATABLE :: IPOBO
      INTEGER , DIMENSION(:,:), ALLOCATABLE :: IKLE
      INTEGER :: I,N,NRVAR,NELEM,NPTFR,DIM1
      CHARACTER(LEN=80), PARAMETER :: TITLE = 'HISTORY FILE'
      DOUBLE PRECISION, PARAMETER :: R=6.37D6
      DOUBLE PRECISION PI,DTR,RTD,CONST
      DOUBLE PRECISION, DIMENSION(:), ALLOCATABLE :: LONG,LAT
!
      INTRINSIC EXP,ATAN
!
!-----------------------------------------------------------------------
!
      ! Prepare output file
      NRVAR = COUNT(SORG)
      N = 0
      ! Make a list of variable names
      ALLOCATE(HISTDAT(IFILE)%VARNAME(NRVAR),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'OUT_HIST::VARNAME')
      DO I=1,MAXVAR
        IF(SORG(I)) THEN
          N = N + 1
          HISTDAT(IFILE)%VARNAME(N)= TEXTE(I)
        ENDIF
      ENDDO
      ! Make the header
      CALL SET_HEADER(OUTFILE%FMT,OUTFILE%LU,TITLE,NRVAR, &
     &                HISTDAT(IFILE)%VARNAME,IERR)
      CALL CHECK_CALL(IERR,'OUT_HIST:SET_HEADER')

      ! Make a fake mesh (NPOIN * 1 )
      ALLOCATE(IKLE(NPOIN,1),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'OUT_HIST::IKLE')
      ALLOCATE(IPOBO(NPOIN),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'OUT_HIST::IPOBO')

! DIMENSION. In case of points (2D): 0-dimensional
!            In case of a profile(3D): 1-dimensional
      IF(NPLAN.GT.1) THEN
        DIM1 = 1
      ELSE
        DIM1 = 0
      ENDIF
      ! Take care. npoin is "3D".
      NPTFR = NPOIN
      NELEM = NPOIN
      DO I=1,NPOIN
        ! Copy station id to ikle
        IKLE(I,1) = LD%STATOUT(I)
        IPOBO(I)  = LD%INDEX(I)
      ENDDO

      IF(.NOT.(PROTYP.EQ.3.AND.KEEP_LONLAT)) THEN
      ! Write the fake mesh
        CALL SET_MESH(OUTFILE%FMT,OUTFILE%LU,DIM1,TYPEELM,NDP, &
     &                NPTFR,NPTIR,NELEM,                    &
     &                NPOIN,IKLE,IPOBO,IPOBO,            &
     &                LD%X,LD%Y,NPLAN,DATE,TIME,         &
     &                X_ORIG,Y_ORIG,IERR,IN_PLACE=.FALSE.)
      ELSE
        PI  = 4.D0*ATAN(1.D0)
        DTR = PI/180.D0
        RTD = 180.D0/PI
        CONST = TAN(0.5D0*LATIT*DTR+0.25D0*PI)
        ALLOCATE(LONG(SIZE(LD%X)),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'OUT_HIST::LONG')
        ALLOCATE(LAT(SIZE(LD%Y)),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'OUT_HIST::LAT')
        DO I=1,SIZE(LD%X)
          LONG(I) = LD%X(I)/R*RTD + LONGIT
          LAT(I) = (2.D0*ATAN(CONST*EXP(LD%Y(I)/R))-0.5D0*PI)*RTD
        ENDDO
      ! Write the fake mesh with coordinates in longitude/latitude
        CALL SET_MESH(OUTFILE%FMT,OUTFILE%LU,DIM1,TYPEELM,NDP, &
     &                NPTFR,NPTIR,NELEM,                    &
     &                NPOIN,IKLE,IPOBO,IPOBO,            &
     &                LONG,LAT,NPLAN,DATE,TIME,         &
     &                X_ORIG,Y_ORIG,IERR,IN_PLACE=.FALSE.)
      ENDIF

      CALL CHECK_CALL(IERR,'OUT_HIST:SET_MESH')

      DEALLOCATE(IPOBO,IKLE)
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE OUTHIST_MAKE_FILE

!                   **************************
                    SUBROUTINE OUTHIST_PREPARE &
!                   **************************
!
      (MODNAME,COORFILE,OUTFILE,MESH2D,NELEM2,NPOIN2,DATE,TIME,MAXVAR, &
       SORG2D,TEXTE,VARSOR,NPLAN,INTERPM,PROTYP,LATIT,LONGIT,KEEP_LONLAT,SPHE)
!
!***********************************************************************
! BIEF
!***********************************************************************
!
!>@brief  Prepares the generation of history files
!
! Steps: Read coordinate files
!        Allocate memory
!        Determine weights for linear interpolation
!        Make output file
!+
!
!history WA BREUGEM (IMDC)
!+        1/9/2020
!+
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param[in]  MODNAME  Name of the calling module
!>@param[in]  COORFILE File structure for the coordinate files
!>@param[in]  OUTFILE  File structure for the output file
!>@param[in]  MESH2D   The mesh
!>@param[in]  NELEM2   Number of 2D elements
!>@param[in]  NPOIN2   Number of 2D nodes
!>@param[in]  DATE     Reference date of the simulation
!>@param[in]  TIME     Reference time of the simulation
!>@param[in]  MAXVAR   Maximum number of variables
!>@param[in]  SORG2D   Mask which variables are written to the file
!>@param[in]  TEXTE    Variable names and units
!>@param[in]  VARSOR   Output data
!>@param[in]  NPLAN    Number of vertical planes
!>@param[in]  INTERPM  Interpolation method
!>@param[in]  PROTYP   Spatial projection type (3: longitude/latitude)
!>@param[in]  LATIT    Latitude of origin point (Mercator conversion)
!>@param[in]  LONGIT   Longitude of origin point (Mercator conversion)
!>@param[in]  KEEP_LONLAT If YES and PROTYP = 3, results are written in
!                         longitude/latitude, not Mercator projection
!>@param[in]  SPHE     If YES, TOMAWAC results are computed
!                      in longitude/latitude (SPHERICAL COORDINATES)
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_PARALLEL
      USE INTERFACE_PARALLEL, ONLY : P_SUM
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=6), INTENT(IN) :: MODNAME
      TYPE(BIEF_FILE), INTENT(IN) :: COORFILE,OUTFILE
      TYPE(BIEF_MESH), INTENT(IN) :: MESH2D
      INTEGER , INTENT(IN) :: NELEM2,NPOIN2,NPLAN
      INTEGER, INTENT(IN) :: MAXVAR
      INTEGER,DIMENSION(3), INTENT(IN) :: DATE,TIME
      INTEGER, INTENT(IN) :: INTERPM
      LOGICAL, INTENT(IN) :: SORG2D(MAXVAR)
      CHARACTER(LEN=32),INTENT(IN) :: TEXTE(MAXVAR)
      TYPE(BIEF_OBJ), INTENT(IN) :: VARSOR
      INTEGER, OPTIONAL, INTENT(IN) :: PROTYP
      DOUBLE PRECISION, OPTIONAL, INTENT(IN) :: LATIT,LONGIT
      LOGICAL, OPTIONAL, INTENT(IN) :: KEEP_LONLAT,SPHE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,NRCOOR,IFILE,NRCOORGLB

      INTEGER IERR
      INTEGER, DIMENSION(2) :: DATA2
      DOUBLE PRECISION, DIMENSION(3) :: DATADD3
      DOUBLE PRECISION, PARAMETER :: R=6.37D6
      DOUBLE PRECISION PS4,TAN1,TAN2,LONGIRAD,LATI0,LONGI0
      LOGICAL YESLL,SPHERI

! Interpolation method: set to 1 for linear interpolation or 0 for
! nearest neighbour interpolation
      INTEGER, PARAMETER :: INTERP_METHOD = 1

      INTEGER NRPOINT,NRTIME,NRCELLLOC,PROJECTION
      CHARACTER(LEN=100)  :: DATASTR
!
      INTRINSIC LOG,TAN,ATAN
!
!-----------------------------------------------------------------------
!
      IF(PRESENT(PROTYP)) THEN
        PROJECTION = PROTYP
      ELSE
        PROJECTION = 1
      ENDIF
!
      IF(PRESENT(LATIT)) THEN
        LATI0 = LATIT
      ELSE
        LATI0 = 0.D0
      ENDIF
!
      IF(PRESENT(LONGIT)) THEN
        LONGI0 = LONGIT
      ELSE
        LONGI0 = 0.D0
      ENDIF
!
      IF(PRESENT(KEEP_LONLAT)) THEN
        YESLL = KEEP_LONLAT
      ELSE
        YESLL = .TRUE.
      ENDIF
!
      IF(PRESENT(SPHE)) THEN
        SPHERI = SPHE
      ELSE
        SPHERI = .FALSE.
      ENDIF
!
!-----------------------------------------------------------------------
!
      ! Read ascii file with input time series
      ! FORMAT: NRTIME, NRPOINTS,
      ! STARTTIME ENDDTIME DT(NRTIME TIMES)
      ! X COORDINATE, Y COORDINATE, STATNR (NRPOINT TIMES)
      !

      ! Check if coordinate file and output file exist
      IF(COORFILE%NAME(1:1).EQ.' ') THEN
        IF(OUTFILE%NAME(1:1).EQ.' ') THEN
          ! History files not used
          RETURN
        ELSE
          WRITE(LU,*)'COORDINATE FILE IS NEEDED WHEN USING HISTORY FILE'
          CALL PLANTE(1)
        ENDIF
      ELSE
        IF(OUTFILE%NAME(1:1).EQ. ' ')THEN
          ! History files not used
          RETURN
        ENDIF
      ENDIF

      ! Add data to the correct file
      NRFILE = NRFILE + 1
      MODULE_LIST(NRFILE) = MODNAME
      YAHIST = .TRUE.

      IF(NRFILE.GT.MAXFILE) THEN
        WRITE (LU,*) 'TOO MANY OUTPUT FILES'
        CALL PLANTE(1)
      ENDIF
      IFILE = NRFILE

      ! Make sure we are at the start of the file, in case it was read
      ! already earlier for another file
      REWIND(COORFILE%LU,IOSTAT=IERR)
      IF(IERR.NE.0) THEN
        WRITE(LU,*) 'ERROR REWINDING FILE ',TRIM(COORFILE%NAME)
        WRITE(LU,*) 'ERROR NUMBER ', IERR
        CALL PLANTE(1)
      ENDIF

      ! Read the number of data
      READ(COORFILE%LU,*,IOSTAT=IERR) DATA2

      IF(IERR.NE.0) THEN
        WRITE(LU,*) 'ERROR READING FILE ',TRIM(COORFILE%NAME)
        WRITE(LU,*) 'ERROR NUMBER ', IERR
        CALL PLANTE(1)
      ENDIF

      TCDAT(IFILE)%NRTIME  = DATA2(1)
      TCDAT(IFILE)%NRPOINT = DATA2(2)

      IF(DEBUG.GT.0) THEN
        WRITE(LU,*) 'NR TIME ', TCDAT(IFILE)%NRTIME, '; NRPOINT ', &
                    TCDAT(IFILE)%NRPOINT
      ENDIF
     
      NRPOINT = TCDAT(IFILE)%NRPOINT
      NRTIME  = TCDAT(IFILE)%NRTIME

      ! Allocate data

      ALLOCATE(TCDAT(IFILE)%XHISTOUT(NRPOINT),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'OUT_HIST::TCDAT.XHISTOUT')
      TCDAT(IFILE)%XHISTOUT = 0.D0

      ALLOCATE(TCDAT(IFILE)%YHISTOUT(NRPOINT),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'OUT_HIST::TCDAT.YHISTOUT')
      TCDAT(IFILE)%YHISTOUT = 0.D0
      
      ALLOCATE(TCDAT(IFILE)%INDEX(NRPOINT),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'OUT_HIST::TCDAT.INDEX')
      TCDAT(IFILE)%INDEX = 0

      ALLOCATE(INTDAT(IFILE)%POINTLIST(NRPOINT,3),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'OUT_HIST::INTDAT.POINTLIST')
      INTDAT(IFILE)%POINTLIST = 0

      ALLOCATE(INTDAT(IFILE)%WEIGHTS(NRPOINT,3),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'OUT_HIST::INTDAT.WEIGHTS')
      INTDAT(IFILE)%WEIGHTS = 0.D0

      ALLOCATE(INTDAT(IFILE)%MASKARR(NRPOINT),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'OUT_HIST::INTDAT.MASKARR')
      INTDAT(IFILE)%MASKARR = .FALSE.

      ALLOCATE(TCDAT(IFILE)%STATNAME(NRPOINT),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'OUT_HIST::TCDAT.STATNAME')
      TCDAT(IFILE)%STATNAME = ''

      ALLOCATE(TCDAT(IFILE)%STATOUT(NRPOINT),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'OUT_HIST::TCDAT.STATOUT')
      TCDAT(IFILE)%STATOUT = 0

      ALLOCATE(TCDAT(IFILE)%THISTSTART(NRTIME),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'OUT_HIST::TCDAT.THISTSTART')
      TCDAT(IFILE)%THISTSTART = 0.D0

      ALLOCATE(TCDAT(IFILE)%THISTEND(NRTIME),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'OUT_HIST::TCDAT.THISTEND')
      TCDAT(IFILE)%THISTEND = 0.D0

      ALLOCATE(TCDAT(IFILE)%DTHIST(NRTIME),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'OUT_HIST::TCDAT.DTHIST')
      TCDAT(IFILE)%DTHIST =0.D0

      ! Read time information in the coordinate file
      DO I=1,NRTIME
        READ(COORFILE%LU,*,IOSTAT=IERR) DATADD3
        IF(IERR.NE.0) THEN
          WRITE(LU,*) 'ERROR READING TIME ',I,' IN FILE ', &
                      COORFILE%TELNAME
          CALL PLANTE(1)
        ENDIF
        TCDAT(IFILE)%THISTSTART(I) = DATADD3(1)
        TCDAT(IFILE)%THISTEND(I)   = DATADD3(2)
        TCDAT(IFILE)%DTHIST(I)     = DATADD3(3)
        IF(DEBUG.GT.0) THEN
          WRITE(LU,*) 'TIME ',I,TCDAT(IFILE)%THISTSTART(I), &
                      TCDAT(IFILE)%THISTEND(I),TCDAT(IFILE)%DTHIST(I)
        ENDIF
      ENDDO

      ! Read coordinates in the coordinate file
      DO I=1,NRPOINT
        READ(COORFILE%LU,*,IOSTAT=IERR) DATADD3,DATASTR
        IF(IERR.NE.0) THEN
          WRITE(LU,*) 'ERROR READING POINT ',I,' IN FILE ', &
                      COORFILE%TELNAME
          CALL PLANTE(1)
        ENDIF
        TCDAT(IFILE)%XHISTOUT(I) = DATADD3(1)
        TCDAT(IFILE)%YHISTOUT(I) = DATADD3(2)
        TCDAT(IFILE)%STATOUT(I)  = DATADD3(3)
        TCDAT(IFILE)%INDEX(I)    = I
        TCDAT(IFILE)%STATNAME(I) = DATASTR
        IF(DEBUG.GT.0) THEN
          WRITE(LU,*) 'XY ',I, &
                TCDAT(IFILE)%XHISTOUT(I),TCDAT(IFILE)%YHISTOUT(I), &
                TCDAT(IFILE)%STATOUT(I)
        ENDIF
      ENDDO

      ! File might be read multiple times, so do not close.

      IF(PROJECTION.EQ.3) THEN
        PS4 = ATAN(1.D0)
        LONGIRAD = LONGI0*PS4/45.D0
        TAN2 = TAN(LATI0*PS4/90.D0+PS4)
        DO I=1,NRPOINT
          TCDAT(IFILE)%XHISTOUT(I) = &
          R*(TCDAT(IFILE)%XHISTOUT(I)*PS4/45.D0-LONGIRAD)
          TAN1 = TAN(TCDAT(IFILE)%YHISTOUT(I)*PS4/90.D0+PS4)
          TCDAT(IFILE)%YHISTOUT(I) = R*(LOG(TAN1)-LOG(TAN2))
        ENDDO
      ENDIF

!----------------------------------------------------------------------
      ! Prepare interpolation

      CALL INTERP_POINT_PREPARE(TCDAT(IFILE)%XHISTOUT, &
           TCDAT(IFILE)%YHISTOUT,TCDAT(IFILE)%NRPOINT,INTDAT(IFILE), &
           INTERPM,MESH2D,MODNAME,PROJECTION,SPHERI)

      ! Determine which points to consider
      INTDAT(IFILE)%MASKARR = INTDAT(IFILE)%POINTLIST(:,1).NE.0
      LOCDAT(IFILE)%NRCELLLOC = COUNT(INTDAT(IFILE)%MASKARR)
      NRCELLLOC = LOCDAT(IFILE)%NRCELLLOC
      IF(DEBUG.GT.0) THEN
        WRITE(LU,*) INTDAT(IFILE)%MASKARR
      ENDIF

      ! Check the total number of points
      NRCOOR = TCDAT(IFILE)%NRPOINT
      IF(NCSIZE.GT.1) THEN
        NRCOORGLB = P_SUM(NRCELLLOC)
      ELSE
        NRCOORGLB = NRCELLLOC
      ENDIF
      IF(NRCOORGLB.LT.NRCOOR) THEN
        WRITE (LU,*) 'WARNING! ',NRCOOR-NRCOORGLB, &
             ' OUTPUT POINTS ARE OUTSIDE THE MODEL DOMAIN.'
        WRITE (LU,*) 'NO HISTORY FILE CAN BE GENERATED FOR THESE POINTS.'
        CALL PLANTE(1)
      ENDIF

      ! Look for point numbers in parallel (to use in gretel afterward)
#if defined (HAVE_MPI)
      IF(NCSIZE.GT.1) THEN
        ALLOCATE(NPOIN_GLB(NCSIZE),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'OUT_HIST::NPOIN_GLB')
        CALL MPI_ALLGATHER(NRCELLLOC,1,MPI_INTEGER,NPOIN_GLB,1,  &
                           MPI_INTEGER,COMM,IERR)
      ENDIF
#endif
!     No more action is needed in case there are no points on this
!     processor
      IF(NRCELLLOC.EQ.0) THEN
        !Deallocate global point list
        IF(NCSIZE.GT.1) THEN
          DEALLOCATE(NPOIN_GLB,STAT=IERR)
        ENDIF
        RETURN
      ENDIF

      ! ALLOCATE DATA
      ALLOCATE(LOCDAT(IFILE)%STATOUT(NRCELLLOC*NPLAN),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'OUT_HIST::LOCDAT.INDEX')
      LOCDAT(IFILE)%STATOUT = 0
      ALLOCATE(LOCDAT(IFILE)%X(NRCELLLOC*NPLAN),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'OUT_HIST::LOCDAT.X')
      LOCDAT(IFILE)%X = 0.D0
      ALLOCATE(LOCDAT(IFILE)%Y(NRCELLLOC*NPLAN),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'OUT_HIST::LOCDAT.Y')
      LOCDAT(IFILE)%Y = 0.D0
      ALLOCATE(LOCDAT(IFILE)%DATAARR(NRCELLLOC*NPLAN),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'OUT_HIST::LOCDAT.DATAARR')
      LOCDAT(IFILE)%DATAARR = 0.D0
      ALLOCATE(LOCDAT(IFILE)%INDEX(NRCELLLOC*NPLAN),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'OUT_HIST::LOCDAT.INDEX')
      LOCDAT(IFILE)%INDEX = 0

!-----------------------------------------------------------------------

      ! Copy id of the data point to local id.
      ! This will be written in IKLE
      CALL COPY_ARR_INT(TCDAT(IFILE)%STATOUT,LOCDAT(IFILE)%STATOUT, &
     &                  INTDAT(IFILE)%MASKARR,NPLAN)
      ! Copy x and y coordinates
      CALL COPY_ARR(TCDAT(IFILE)%XHISTOUT,LOCDAT(IFILE)%X, &
     &              INTDAT(IFILE)%MASKARR,NPLAN)
      CALL COPY_ARR(TCDAT(IFILE)%YHISTOUT,LOCDAT(IFILE)%Y, &
     &              INTDAT(IFILE)%MASKARR,NPLAN)
      ! Copy index (used for parallel merging)
      CALL COPY_ARR_INT(TCDAT(IFILE)%INDEX,LOCDAT(IFILE)%INDEX, &
     &                  INTDAT(IFILE)%MASKARR,NPLAN,.TRUE.)

!----------------------------------------------------------------------

      ! Open file for writing
       CALL OUTHIST_MAKE_FILE(OUTFILE,MAXVAR,IFILE,SORG2D,TEXTE, &
     &                        NRCELLLOC*NPLAN,LOCDAT(IFILE),NPLAN,DATE, &
     &                        TIME,MESH2D%X_ORIG,MESH2D%Y_ORIG,IERR, &
     &                        PROJECTION,LATI0,LONGI0,YESLL)
      ! Initialize the time step
      HISTDAT(IFILE)%HISTSTEP = 0

      ! Deallocate global point list
      IF(NCSIZE.GT.1) THEN
        DEALLOCATE(NPOIN_GLB,STAT=IERR)
      ENDIF
!
!-----------------------------------------------------------------------
!
      END SUBROUTINE OUTHIST_PREPARE

!                   ******************
                    SUBROUTINE OUTHIST &
!                   ******************
!
      (MODNAME,OUTFILE,TIME,NPOIN2,NPLAN,MAXVAR,SORGND,VARSOR,ISDIR)
!
!***********************************************************************
! BIEF
!***********************************************************************
!
!>@brief    Writes history data to a file
!+
!+   Steps: Interpolate data
!+          Write data
!+
!
!history WA BREUGEM (IMDC)
!+        1-9-2020
!+
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@ param[in]   MODNAME   Name of the calling module
!>@ param[in]   OUTFILE   Structure with data of the output file
!>@ param[in]   TIME      Time (in seconds since the reference time) of
!                         the current time step
!>@ param[in]   NPOIN2    Number of 2D points
!>@ param[in]   NPLAN     Number of vertical planes
!>@ param[in]   MAXVAR    Maximum number of variables
!>@ param[in]   SORGND    Mask specifying which variable to write
!>@ param[in]   ISDIR     Mask specifying which variable is a direction
!>@ param[in]   VARSOR    Data of the variables for output
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=6), INTENT(IN) :: MODNAME
      TYPE(BIEF_FILE), INTENT(IN)  :: OUTFILE
      DOUBLE PRECISION, INTENT(IN) :: TIME
      INTEGER, INTENT(IN) :: MAXVAR
      INTEGER, INTENT(IN) :: NPOIN2,NPLAN
      LOGICAL, INTENT(IN) :: SORGND(MAXVAR)
      LOGICAL, INTENT(IN), OPTIONAL :: ISDIR(MAXVAR)
      TYPE(BIEF_OBJ), INTENT(IN) :: VARSOR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IFILE,I,IERR,IPLAN,IVAR,NRCELLLOC,NRPOINT,HISTSTEP
      DOUBLE PRECISION, POINTER, DIMENSION(:) :: TMPDAT, OUTDAT
      LOGICAL LEO,INTDIR
!
!-----------------------------------------------------------------------
!
      ! Find the right module
      IF(NRFILE.EQ.0) THEN
        RETURN
      ENDIF
      DO IFILE=1,NRFILE
        IF(MODULE_LIST(IFILE)(1:6).EQ.MODNAME(1:6)) THEN
          EXIT
        ENDIF
        IF(IFILE.EQ.NRFILE) THEN
          ! No file for this module
          RETURN
        ENDIF
      ENDDO

      ! Make sure the right output period is there
      CALL HISTPERIOD (MODNAME,TIME,LEO)
      IF(.NOT.LEO) THEN
        RETURN
      ENDIF
      NRCELLLOC = LOCDAT(IFILE)%NRCELLLOC
      IF(NRCELLLOC.EQ.0) THEN
        RETURN
      ENDIF
      HISTSTEP = HISTDAT(IFILE)%HISTSTEP

      NRPOINT = TCDAT(IFILE)%NRPOINT

      ! Interpolate and write history data
      IVAR = 0
      DO I=1,MAXVAR
        IF(SORGND(I)) THEN
          IF(PRESENT(ISDIR)) THEN
            INTDIR = ISDIR(I)
          ELSE
            INTDIR = .FALSE.
          ENDIF
          IVAR = IVAR +1
          LOCDAT(IFILE)%DATAARR = 0.D0
          ! Interpolation of 2-d variables
          DO IPLAN=1,NPLAN
            TMPDAT => VARSOR%ADR(I)%P%R((IPLAN-1)*NPOIN2+1:IPLAN*NPOIN2)
            OUTDAT => LOCDAT(IFILE)%DATAARR((IPLAN-1)*NRCELLLOC+1:IPLAN*NRCELLLOC)
            CALL INTERP_POINT(INTDAT(IFILE),NRPOINT,TMPDAT,OUTDAT, &
                              NRCELLLOC,INTDIR)
          ENDDO
          ! Add data to file
          CALL ADD_DATA(OUTFILE%FMT,OUTFILE%LU, &
                        HISTDAT(IFILE)%VARNAME(IVAR),TIME, &
                        HISTDAT(IFILE)%HISTSTEP,IVAR.EQ.1, &
                        LOCDAT(IFILE)%DATAARR,NRCELLLOC*NPLAN,IERR)
          CALL CHECK_CALL(IERR,'OUT_HIST:ADD_DATA')
        ENDIF
      ENDDO
      ! Update counter for the time step in the file
      HISTDAT(IFILE)%HISTSTEP = HISTDAT(IFILE)%HISTSTEP + 1
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE OUTHIST

!                   **********************
                    SUBROUTINE OUTHIST_END
!                   **********************
!
!
!***********************************************************************
! BIEF
!***********************************************************************
!
!>@brief    Resets the module for writing history files and cleans all
!           memory
!
!history WA BREUGEM (IMDC)
!+        1/09/2020
!+
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,IERR
!
!-----------------------------------------------------------------------
!
! Reset default values
      IF(IS_CLEAN) THEN
        RETURN
      ENDIF
      IS_CLEAN = .TRUE.
      IS_INIT  = .FALSE.

! Deallocate arrays
      DO I=1,NRFILE
        DEALLOCATE(INTDAT(I)%WEIGHTS)
        DEALLOCATE(INTDAT(I)%POINTLIST)
        DEALLOCATE(INTDAT(I)%MASKARR)

        IF(LOCDAT(I)%NRCELLLOC.GT.0) THEN
          DEALLOCATE(LOCDAT(I)%STATOUT)
          DEALLOCATE(LOCDAT(I)%X)
          DEALLOCATE(LOCDAT(I)%Y)
          DEALLOCATE(LOCDAT(I)%DATAARR)
        ENDIF

        DEALLOCATE(TCDAT(I)%STATNAME)
        DEALLOCATE(TCDAT(I)%STATOUT)
        DEALLOCATE(TCDAT(I)%XHISTOUT)
        DEALLOCATE(TCDAT(I)%YHISTOUT)
        DEALLOCATE(TCDAT(I)%THISTSTART)
        DEALLOCATE(TCDAT(I)%THISTEND)
        DEALLOCATE(TCDAT(I)%DTHIST)

        IF(LOCDAT(I)%NRCELLLOC.GT.0) THEN
          DEALLOCATE(HISTDAT(I)%VARNAME)
        ENDIF
      ENDDO
      DEALLOCATE(INTDAT,STAT=IERR)
      DEALLOCATE(TCDAT,STAT=IERR)
      DEALLOCATE(LOCDAT,STAT=IERR)
      DEALLOCATE(HISTDAT,STAT=IERR)
      DEALLOCATE(MODULE_LIST)

      ! Reset the number of files
      NRFILE = 0
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE OUTHIST_END

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!                         COPY ROUTINES
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

!                   *******************
                    SUBROUTINE COPY_ARR &
!                   *******************
!
      (DATAIN,DATAOUT,MASKARR,NRCOPY)
!
!***********************************************************************
! BIEF
!***********************************************************************
!
!>@brief    Copies data to an array, eliminating masks
!
!history WA BREUGEM (IMDC)
!+        1/09/2020
!+
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param[in]     DATAIN  Input data
!>@param[in,out] DATAOUT Output data
!>@param[in]     MAKSARR Mask to apply to the data
!>@param[in]     NRCOPY  Number of copies that need to be made of the
!                        data
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, DIMENSION(:), INTENT(IN) :: DATAIN
      DOUBLE PRECISION, DIMENSION(:), INTENT(INOUT) :: DATAOUT
      LOGICAL, DIMENSION(:),INTENT(IN) :: MASKARR
      INTEGER, INTENT(IN) :: NRCOPY
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,J,N
!
!-----------------------------------------------------------------------
!
      N = 1
      DO J=1,NRCOPY
        DO I=1,SIZE(DATAIN)
          IF(MASKARR(I)) THEN
            DATAOUT(N) = DATAIN(I)
            N = N + 1
          ENDIF
        ENDDO
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE COPY_ARR

!                   ***********************
                    SUBROUTINE COPY_ARR_INT &
!                   ***********************
!
      (DATAIN,DATAOUT,MASKARR,NRCOPY,IS3D)
!
!***********************************************************************
! BIEF
!***********************************************************************
!
!>@brief    Copies data to an array, eliminating masks
!
!history WA BREUGEM (IMDC)
!+        1/09/2020
!+
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param[in]     DATAIN  Input data
!>@param[in,out] DATAOUT Output data
!>@param[in]     MAKSARR Mask to apply to the data
!>@param[in]     NRCOPY  Number fo copies that need to be made of the
!                        data
!>@param[in]     IS3D (optional) If true, each layer gets a new number
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, DIMENSION(:), INTENT(IN) :: DATAIN
      INTEGER, DIMENSION(:), INTENT(INOUT) :: DATAOUT
      LOGICAL, DIMENSION(:), INTENT(IN) :: MASKARR
      INTEGER, INTENT(IN) :: NRCOPY
      LOGICAL, OPTIONAL, INTENT(IN) :: IS3D
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,N,J,NPOIN,NRADD
!
!-----------------------------------------------------------------------
!
      N = 1
      NPOIN = SIZE(DATAIN)
      NRADD = 0
      IF(PRESENT(IS3D)) THEN
        IF(IS3D) THEN
          NRADD = NPOIN
        ENDIF
      ENDIF
      DO J=1,NRCOPY
        DO I=1,NPOIN
          IF(MASKARR(I)) THEN
            DATAOUT(N) = DATAIN(I)+ (J-1)*NRADD
            N = N + 1
          ENDIF
        ENDDO
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE COPY_ARR_INT


!=======================================================================

      END MODULE OUT_HISTORY
