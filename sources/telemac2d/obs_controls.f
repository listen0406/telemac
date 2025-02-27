!                       *******************
                        MODULE OBS_CONTROLS
!                       *******************
!
!***********************************************************************
! BIEF   V9P1
!***********************************************************************
!
!brief    Module containing subroutines to do with controls read
!+        from files.
!
!history  S.E. BOURBAN (EDF R&D)
!+        13/07/2024
!+        V9P1
!+        Initial implementation.
!+        This work was originally implemented with obstacles by the
!+        same author.
!
!details
!+       Control locations are provided by the user to extract
!+         hydraulique information from a user-given location in the
!+         domain, so that it can be used to control the parameter of
!+         of an obstacle.
!+       For instance, you can vary the crest hight of a weir depending
!+         on the water level somewhere upstream of the weir.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
!
      IMPLICIT NONE
!
      PRIVATE
      PUBLIC :: OBS_FTS,OBS_FHY,GET_OBS_CONTROLS,READ_FIC_OBS_CONTROLS
!
!=======================================================================
!
!       1) TYPES OF STRUCTURES
!
!     NOTE:
!
!-----------------------------------------------------------------------
!
      TYPE OBS_FILECTRLS
        INTEGER :: NCOL,NROW,NCAR, IFIC, IDR
        LOGICAL :: DEJA = .FALSE.
        INTEGER :: MCAR = 9
        CHARACTER(LEN=9), DIMENSION(:), ALLOCATABLE :: CHOIX
        DOUBLE PRECISION, DIMENSION(:,:), ALLOCATABLE :: VALUES
        DOUBLE PRECISION, DIMENSION(:), ALLOCATABLE :: DRIVE
      END TYPE OBS_FILECTRLS
!
!=======================================================================
!
!       2) COMMON VARIABLES
!
!     NOTE:
!       OBS_CTRLFILE CAN BE USED FOR BOTH OBS_FTS AND OBS_FHY
!
!-----------------------------------------------------------------------
!
      TYPE(OBS_FILECTRLS) :: OBS_FTS, OBS_FHY
!
!=======================================================================
!
      CONTAINS
!
!=======================================================================
!
!                    ********************************
                     SUBROUTINE READ_FIC_OBS_CONTROLS
!                    ********************************
!
     &( IFIC,FIC )
!
!***********************************************************************
! BIEF   V9P1
!***********************************************************************
!
!brief    Reads user controls to obstacle operations from ASCII files.
!+        Works for both:
!+        - TEMPORAL CONTROL FILE FOR THE OBSTACLES
!+        - FILE OF VARIABLE SETTINGS FOR THE OBSTACLES
!
!history  S.E. BOURBAN (EDF R&D)
!+        01/02/2021
!+        V9P1
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| IFIC    |-->| UNIT DEFINING FILE OF CONTROLS
!| FIC     |<->| THE FILE STRUCTURE FOR FUTURE USES
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER,                INTENT(IN) :: IFIC
      TYPE(OBS_FILECTRLS), INTENT(INOUT) :: FIC
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,J,K0,K1,K2,K3,K4,IERR
      CHARACTER(LEN=2500) :: STRING
      DOUBLE PRECISION ALPHA
!
!-----------------------------------------------------------------------
!
      IF(.NOT.FIC%DEJA) THEN
!
      FIC%NCOL = 0
      FIC%NROW = 0
      FIC%IFIC = IFIC ! FOR THE FUN OF IT
      FIC%DEJA = .TRUE.
!
!     _________________________________________________________________
!     COUNT COLUMNS AND ROWS FOR MEMORY ALLOCATION
      IERR = 0
 100  CONTINUE
      READ(IFIC,'(A)',END=103) STRING
      CALL MAJUS(STRING)
!     _________________________________________________________________
!     SKIP BLANCK LINE AND COMMENTS STARTING WITH '#'
      K1 = VERIFY(STRING, ' ')
      IF(K1.EQ.0) THEN
        GO TO 100
      ELSEIF(STRING(K1:K1).EQ.'#') THEN
        GO TO 100
      ENDIF
      K4 = VERIFY(STRING, ' ', BACK=.TRUE.)
!     _________________________________________________________________
!     PARSE NUMBER OF COLUMN HEADINGS
 101  CONTINUE
!     MOVE TO THE NEXT COLUMN
      K0 = MAX(INDEX(STRING(K1:K4+2), ' '),
     &         INDEX(STRING(K1:K4+2), CHAR(9))) + K1-1
!     STRIP TO THE END OF THE FIRST KEYWORD
      K1 = VERIFY(STRING(K0:K4), ' ') + K0-1
      FIC%NCOL = FIC%NCOL + 1
      IF(K1.LT.K4) GOTO 101
!     _________________________________________________________________
!     DUMMY READ OF UNITS
      READ(IFIC,'(A)',END=103) STRING
!     _________________________________________________________________
!     PARSE NUMBER OF LINES
 102  CONTINUE
      READ(IFIC,'(A)',END=103) STRING
!     _________________________________________________________________
!     SKIP BLANCK LINE AND COMMENTS STARTING WITH '#'
      K1 = VERIFY(STRING, ' ')
      IF(K1.EQ.0) THEN
        GO TO 102
      ELSEIF(STRING(K1:K1).EQ.'#') THEN
        GO TO 102
      ENDIF
      FIC%NROW = FIC%NROW + 1
!
      GOTO 102
 103  CONTINUE
      IF(FIC%NROW.LE.1) THEN
        WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_OBS_CONTROLS'
        WRITE(LU,*) '    DEFINITION OF A TIME PROFILE REQUIRES'
        WRITE(LU,*) '    AT LEAST TWO TIME FRAMES '
        CALL PLANTE(1)
        STOP
      ENDIF
!     _________________________________________________________________
!     ALLOCATE
      FIC%NCOL = FIC%NCOL - 1
      ALLOCATE(FIC%CHOIX(FIC%NCOL))
      ALLOCATE(FIC%DRIVE(FIC%NROW))
      FIC%DRIVE = 0.D0
      ALLOCATE(FIC%VALUES(FIC%NCOL,FIC%NROW))
      FIC%VALUES = 0.D0
!
      REWIND(IFIC)
!     _________________________________________________________________
!     READ CHOIX
      IERR = 0
 200  CONTINUE
      READ(IFIC,'(A)',END=203) STRING
      CALL MAJUS(STRING)
!     _________________________________________________________________
!     SKIP BLANCK LINE AND COMMENTS STARTING WITH '#'
      K1 = VERIFY(STRING, ' ')
      IF(K1.EQ.0) THEN
        GO TO 200
      ELSEIF(STRING(K1:K1).EQ.'#') THEN
        GO TO 200
      ENDIF
      K4 = VERIFY(STRING, ' ', BACK=.TRUE.)
!     _________________________________________________________________
!     PARSE EADINGS INTO CHOIX
      I = 0
!     IGNORE THE TIME
      K0 =  MAX(INDEX(STRING(K1:K4+2), ' '),
     &          INDEX(STRING(K1:K4+2), CHAR(9))) + K1-1
      K2 = VERIFY(STRING(K0:K4), ' ') + K0-1
 201  CONTINUE
      K1 = K2
!     MOVE TO THE NEXT COLUMN
      K0 = MAX(INDEX(STRING(K1:K4+2), ' '),
     &         INDEX(STRING(K1:K4+2), CHAR(9))) + K1-1
!     STRIP TO THE END OF THE FIRST KEYWORD
      K2 = VERIFY(STRING(K0:K4), ' ') + K0-1
      I = I + 1
      FIC%CHOIX(I)(1:) = STRING(K1:K0-1)
      IF(K2.LT.K4) GOTO 201
!     _________________________________________________________________
!     DUMMY READ OF UNITS
      READ(IFIC,'(A)',END=203) STRING
!     _________________________________________________________________
!     PARSE NUMBER OF LINES HEADINGS
      J = 0
 202  CONTINUE
      READ(IFIC,'(A)',END=203) STRING
!     _________________________________________________________________
!     SKIP BLANCK LINE AND COMMENTS STARTING WITH '#'
      K1 = VERIFY(STRING, ' ')
      IF(K1.EQ.0) THEN
        GO TO 202
      ELSEIF(STRING(K1:K1).EQ.'#') THEN
        GO TO 202
      ENDIF
      K4 = VERIFY(STRING, ' ', BACK=.TRUE.)
      J = J + 1
      READ(STRING(K1:K4),*) FIC%DRIVE(J),(FIC%VALUES(I,J), I=1,FIC%NCOL)
!
      GOTO 202
 203  CONTINUE
      FIC%IDR = 1
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE READ_FIC_OBS_CONTROLS
!
!=======================================================================
!
!                      ***************************
                       SUBROUTINE GET_OBS_CONTROLS
!                      ***************************
!
     &( VAR,WHAT,DR,FIC )
!
!***********************************************************************
! BIEF   V9P1
!***********************************************************************
!
!brief    Interpolate values read from either of the following 2 files:
!+        - TEMPORAL CONTROL FILE FOR THE OBSTACLES
!+        - FILE OF VARIABLE SETTINGS FOR THE OBSTACLES
!
!history  S.E. BOURBAN (EDF R&D)
!+        01/02/2021
!+        V9P1
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| VAR     |-->| VALUE RETURNED
!| WHAT    |-->| VARIABLE'S HEADER NAME TO BE EXTRATED AND INTERPOLATED
!| DR      |-->| CURRENT DRIVER REFERING TO THE FIRST COLUMN OF THE FILE
!| FIC     |<->| THE FILE STRUCTURE OF THE OBJECT
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=9),       INTENT(IN) :: WHAT
      DOUBLE PRECISION,       INTENT(IN) :: DR
      DOUBLE PRECISION,       INTENT(INOUT) :: VAR
      TYPE(OBS_FILECTRLS), INTENT(INOUT) :: FIC
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,J
      DOUBLE PRECISION ALPHA
!
!-----------------------------------------------------------------------
!
!     _________________________________________________________________
!     LOOKING FOR MORE TIME
 300  CONTINUE
      IF(DR.GE.FIC%DRIVE(FIC%IDR) .AND. DR.LT.FIC%DRIVE(FIC%IDR+1))
     &  GOTO 301
      FIC%IDR = FIC%IDR + 1
      GOTO 300
 301  CONTINUE
      ALPHA = (DR-FIC%DRIVE(FIC%IDR)) /
     &  (FIC%DRIVE(FIC%IDR+1)-FIC%DRIVE(FIC%IDR))
!
!     _________________________________________________________________
!     LOOKING FOR MORE CHOICES
      I = 0
      DO J=1,FIC%NCOL
        IF(WHAT(1:9).EQ.FIC%CHOIX(J)(1:9)) I = J
      ENDDO
      IF(I.EQ.0) THEN
        WRITE(LU,*) '/!\ ERROR IN SUBROUTINE GET_OBS_CONTROLS'
        WRITE(LU,*) '    COULD NOT FIND THE COLUMN HEADING ',WHAT(1:9)
        CALL PLANTE(1)
        STOP
      ENDIF
!
!     _________________________________________________________________
!     INTERPOLATING VALUES
      VAR = (1.D0-ALPHA)*FIC%VALUES(I,FIC%IDR) +
     &  ALPHA*FIC%VALUES(I,FIC%IDR+1)
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_OBS_CONTROLS
!
!=======================================================================
!
      END MODULE OBS_CONTROLS
