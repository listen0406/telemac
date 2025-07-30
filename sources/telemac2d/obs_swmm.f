!                         ***************
                          MODULE OBS_SWMM
!                         ***************
!
!**********************************************************************
! BIEF   V8P5
!**********************************************************************
!
!brief
!+      Principal module to interface with SWMM from the US-EPA.
!
!history  S.E.BOURBAN (EDF), D.TINGYU, Z.YUE, Z.LU (YUANSUAN)
!+        20/01/2024
!+        V8P5
!+    First implementation within the obstacle structure.
!
!details
!+      Principal module to interface with the open source software
!+        SWMM from the US-EPA (Storm Water Management Model), which
!+        predicts runoff quantity and quality from drainage systems
!+      SWMM is written in C/C++. The TELEMAC module SWMM provides
!+        Fortran interfaces to the main C/C++ function of SWMM.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE, INTRINSIC :: ISO_C_BINDING
#if defined HAVE_SWMM
      USE INTERFACE_SWMM
#endif
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL, ONLY: P_MAX, P_MIN, P_SUM
      USE BIEF_DEF !, ONLY : IPID, MESH ...
      USE OBS_POND
      USE OBS_GEOMETRY, ONLY :
     &  OBJ_OBSTACLE, OBJ_VARIABLES, S_SMOOTH, T_SMOOTH
!
      IMPLICIT NONE
!
!======================================================================
!
!     STRUCTURE OBJ_SWMM
!      > KWORD and parameters, GEO and VAR
!
!----------------------------------------------------------------------
!
      TYPE OBJ_SWMM
!
        INTEGER :: OLAW = 1
        DOUBLE PRECISION :: ALPHA = 0.4D0
        DOUBLE PRECISION :: CW,SM,CO,AM,CWDTD(2)
        CHARACTER(LEN=32) :: NPOND = ''
        INTEGER :: SHAPE,TYPE
        INTEGER(C_INT) :: SID
!
        INTEGER :: NWORD = 13
        CHARACTER(LEN=32) :: KWORD(13) = (/
     &    'TYPE OF HYDRAULIC LAW           ' ,    !   1: OLAW
     &    'DISCHARGE COEFFICIENT           ' ,    !   2: ALPHA
     &    'TIME RELAXATION FACTOR          ' ,    !   3: GEO%ALAX
     &    'NUMBER OF RELAXATION STEPS      ' ,    !   4: GEO%NLAX
     &    'DISTANCE OF INFLUENCE           ' ,    !   5: GEO%CTRLR
     &    'NAME OF THE PAIRED STORAGE POND ' ,    !   6: NPOND
     &    'MANHOLE SECTIONAL SHAPE         ' ,    !   7: SHAPE
!           0:CIRCULAR ; 1:RECTANGULAR ; 2:
     &    'MANHOLE OPENING DIAMETER        ' ,    !   8: CWDTD(1)
     &    'MANHOLE OPENING WIDTHS          ' ,    !   9: CWDTD(2)
     &    'MANHOLE WEIR FLOW COEFFICIENT   ' ,    !  10: CW
     &    'MANHOLE ORIFICE FLOW COEFFICIENT' ,    !  11: CO
     &    'MANHOLE CRICUMFERENCE           ' ,    !  12: SM
     &    'MANHOLE SURFACE AREA            ' /)   !  13: AM
!
        TYPE(OBJ_OBSTACLE) :: GEO
        TYPE(OBJ_VARIABLES) :: VAR
!
      END TYPE OBJ_SWMM
!
!======================================================================
!
!     SAVED ARRAY OF JUNCTIONS (SIMILAR TO OBJ_CTRL)
!
      INTEGER N_CTRLJCTS
      TYPE(OBJ_SWMM), ALLOCATABLE, DIMENSION(:) :: OBS_SWM
!
!     UNIT CONVERSION FOR SWMM
!
      DOUBLE PRECISION, PARAMETER :: FT = 3.2808D0
!
!
!======================================================================
!
      CONTAINS
!
!======================================================================
!
!                        ***************************
        DOUBLE PRECISION FUNCTION GET_SWM_HYDRAULICS
!                        ***************************
     &( AT,LT,GRAV,J,DT,HS )
!
!**********************************************************************
! BIEF   V8P4
!**********************************************************************
!
!brief    Calculate the exchange flow of the applied junction through
!+        weir formula and set inflow of the junction to SWMM.
!
!history  S.E. BOURBAN (EDF R&D), D.TINGYU, Z.YUE, Z.LU (YUANSUAN)
!+        08/08/2024
!+        V9P0
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| LT            |-->| CURRENT TIME ITERATION (FROM 0 AT THE START)
!| AT            |-->| CURRENT TIME IN SECOND
!| GRAV          |-->| GRAVITY
!| J             |-->| ID NUMBER OF THE OBSTACLE
!| DT            |-->| TIME STEP IN SECONDS
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER, INTENT(IN) :: LT, J
      DOUBLE PRECISION, INTENT(IN) :: AT,GRAV,DT,HS
!
      DOUBLE PRECISION :: NEWDEP,FULDEP,JAREA,QSWMM
      DOUBLE PRECISION :: CW,SM, CO,AM, V_CALC,V_NODE
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     GET JUNCTION INFORMATION FROM SWMM ON FIRST PROC
!
      NEWDEP = 0.D0
      FULDEP = 0.D0
#if defined HAVE_SWMM
      IF( IPID.EQ.0 .OR. NCSIZE.LE.1 ) THEN
        NEWDEP = GET_NEWDEPTH(OBS_SWM(J)%SID)/FT
        FULDEP = GET_FULLDEPTH(OBS_SWM(J)%SID)/FT
      ENDIF
      IF( NCSIZE.GE.1 ) THEN
        NEWDEP = P_SUM( NEWDEP )
        FULDEP = P_SUM( FULDEP )
      ENDIF
#endif
!
      CW = OBS_SWM(J)%CW
      CO = OBS_SWM(J)%CO
      SM = OBS_SWM(J)%SM
      AM = OBS_SWM(J)%AM
!     _________________________________________________________________
!     DISCHARGE LAWS FOR MANHOLE
!
!     ~~> STATE: TOTALLY IMMERGE AND FLOW GO INTO JUNCTIONS
      IF( NEWDEP.LT.FULDEP ) THEN
!
        QSWMM = CW * SM * HS * SQRT( 2.D0*GRAV*HS )
!
!     ~~> STATE: SUBMERGE BUT FLOW GO INTO MANHOLE
      ELSEIF( NEWDEP.GE.FULDEP .AND. NEWDEP.LT.(HS+FULDEP) ) THEN
!
        QSWMM = CO * AM * SQRT( 2.D0*GRAV*( FULDEP+HS-NEWDEP ) )
!
!     ~~> STATE: ZERO INFLOW TO SWMM - ONLY OVERFLOW OUT OF MANHOLE
      ELSE
!
        QSWMM = 0.0
!
      ENDIF
!
      GET_SWM_HYDRAULICS = QSWMM
!
!----------------------------------------------------------------------
!
      RETURN
      END FUNCTION GET_SWM_HYDRAULICS
!
!======================================================================
!
!                     ********************************
                      SUBROUTINE READ_FIC_SWM_SETTINGS
!                     ********************************
!
     &( IFIC,J )
!
!**********************************************************************
! BIEF   V8P5
!**********************************************************************
!
!brief    Set a default value for all parameters defining junctions
!+        (see DICO in the module declaration above).
!+        Then reads and set these with the values read from the user
!+        file : FILE OF SETTINGS FOR THE CONTROL LOCATION to
!
!history  S.E. BOURBAN (EDF R&D)
!+        01/02/2021
!+        V8P3
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| IFIC    |-->| UNIT DEFINING FILE OF SETTINGS FOR THE OBSTACLES
!| J       |-->| ID NUMBER OF THE OBSTACLE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER, INTENT(IN) ::  IFIC, J
      INTEGER I, K, K0, K1, K2, K3, K4, K5
!
      CHARACTER(LEN=2500) :: STRING,FIELDS
      DOUBLE PRECISION :: PI
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      PI = 4.D0 * ATAN( 1.D0 )
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!     _________________________________________________________________
!     READ NUMBER OF OBSTACLES FOR MEMORY ALLOCATION
!
 100  CONTINUE
!
      READ(IFIC,'(A)',END=201) STRING
!
      K1 = VERIFY(STRING, ' ')
      IF( K1.EQ.0 ) THEN
        GO TO 100
      ELSEIF( STRING(K1:K1).EQ.'#' ) THEN
        GO TO 100
      ENDIF
!     _________________________________________________________________
!     PARSE SIZES OF ( KEYWORD : VALUE )
!
!     STRIP SPACES
      K4 = VERIFY(STRING, ' ', BACK=.TRUE.)
!     MOVE TO THE COLUMN SYMBOL
      K0 =  MAX( INDEX(STRING(K1:K4), ':'),
     &           INDEX(STRING(K1:K4), '=') ) + K1-1
!     STRIP TO THE END OF THE FIRST KEYWORD
      K2 = VERIFY(STRING(K1:K0-1), ' ',BACK=.TRUE.) + K1-1
!     MOVE AFTER THE COLUMN SYMBOL
      K3 = VERIFY(STRING(K0+1:K4), ' ') + K0
!     SAFEGUARD LOWER CASE REFERENCES BEFORE SWITCHING
      FIELDS = STRING
      CALL MAJUS(STRING)
!     _________________________________________________________________
!     FIND THE ASSOCIATED KEYWORD
!
      K = 0
      DO I = 1,OBS_SWM(J)%NWORD
        K5 = VERIFY(OBS_SWM(J)%KWORD(I), ' ', BACK=.TRUE.)
        IF (OBS_SWM(J)%KWORD(I)(1:K5).EQ.STRING(K1:K2) ) THEN
          K = I
        ENDIF
      END DO
!     _________________________________________________________________
!     SET THE VALUE OF THAT KEYWORD
!
      IF( K.EQ.1 ) THEN
        READ(FIELDS(K3:K4),*) OBS_SWM(J)%OLAW
      ELSEIF( K.EQ.2 ) THEN
        READ(FIELDS(K3:K4),*) OBS_SWM(J)%ALPHA
      ELSEIF( K.EQ.3 ) THEN
        READ(FIELDS(K3:K4),*) OBS_SWM(J)%GEO%ALAX
      ELSEIF( K.EQ.4 ) THEN
        READ(FIELDS(K3:K4),*) OBS_SWM(J)%GEO%NLAX
      ELSEIF( K.EQ.5 ) THEN
        READ(FIELDS(K3:K4),*) OBS_SWM(J)%GEO%CTRLS%CTRLR
      ELSEIF( K.EQ.6 ) THEN
        OBS_SWM(J)%NPOND(1:) = TRIM(FIELDS(K3:K4))
        OBS_SWM(J)%GEO%PONDID = -1
      ELSEIF( K.EQ.7 ) THEN
        READ(FIELDS(K3:K4),*) OBS_SWM(J)%SHAPE
      ELSEIF( K.EQ.8 ) THEN
        READ(FIELDS(K3:K4),*) OBS_SWM(J)%CWDTD(1)
!       ~> ASSUME SHAPE = 1
        OBS_SWM(J)%SM = PI*OBS_SWM(J)%CWDTD(1)
        OBS_SWM(J)%AM = PI*(OBS_SWM(J)%CWDTD(1)**2)/4.D0
      ELSEIF( K.EQ.9 ) THEN
!       PARSE ARRAY OF ';'-SEPARATED VALUES
!       1. COUNT ';' AND REPLACE BY SPACES
        FIELDS(K4+1:K4+1) = ';'
        I = 1
        K2 = INDEX(FIELDS(1:K4+1), ';', BACK=.TRUE.)
        K1 = INDEX(FIELDS(K3:K4+1), ';') + K3 - 1
        DO WHILE( K1.LT.K2 )
          I = I + 1
          FIELDS(K1:K1) = ' '
          K1 = INDEX(FIELDS(K1+1:K4+1), ';') + K1
        ENDDO
!       2. READ SINGLE OR PAIRED VALUES
        IF( I.EQ.1 ) THEN
          READ(FIELDS(K3:K4),*) OBS_SWM(J)%CWDTD(1)
          OBS_SWM(J)%CWDTD(2) = OBS_SWM(J)%CWDTD(1)
        ELSEIF( I.EQ.2 ) THEN
          READ(FIELDS(K3:K4),*) OBS_SWM(J)%CWDTD(:)
        ELSE
          GOTO 101
        ENDIF
!       ~> ASSUME SHAPE = 2
        OBS_SWM(J)%SM = 2.D0*( OBS_SWM(J)%CWDTD(1)+OBS_SWM(J)%CWDTD(2) )
        OBS_SWM(J)%AM = OBS_SWM(J)%CWDTD(1)*OBS_SWM(J)%CWDTD(2)
      ELSEIF( K.EQ.10 ) THEN
        READ(FIELDS(K3:K4),*) OBS_SWM(J)%CW
      ELSEIF( K.EQ.11 ) THEN
        READ(FIELDS(K3:K4),*) OBS_SWM(J)%CO
      ELSEIF( K.EQ.12 ) THEN
        READ(FIELDS(K3:K4),*) OBS_SWM(J)%SM
      ELSEIF( K.EQ.13 ) THEN
        READ(FIELDS(K3:K4),*) OBS_SWM(J)%AM
      ELSE
        GOTO 201
      ENDIF
!
      GOTO 100
!
 101  CONTINUE
      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_SWM_SETTINGS'
      WRITE(LU,*) '    THE JUNCTION DEFINITION IS EXPECTING SINGLE'
      WRITE(LU,*) '    OR PAIRED VALUES, WHICH IS NOT THE CASE FOR'
      WRITE(LU,*) '    THIS KEYWORD : ',FIELDS(K3:K4)
      CALL PLANTE(1)
      STOP
!
 201  CONTINUE
      BACKSPACE(IFIC)
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE READ_FIC_SWM_SETTINGS
!
!======================================================================
!
!                     ********************************
                      SUBROUTINE READ_FIC_SWM_GEOMETRY
!                     ********************************
!
     &( IFIC )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER, INTENT(IN) :: IFIC
!
      INTEGER, PARAMETER :: SIZELIGN = 30000
      CHARACTER(LEN=SIZELIGN) :: LIGNE
      INTEGER :: IDEB,IFIN,ILIN,ITYP
      DOUBLE PRECISION :: PI
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      PI = 4.D0 * ATAN( 1.D0 )
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!     _________________________________________________________________
!     GET THE NUMBER OF SWMM NODES
!
      N_CTRLJCTS = -1
      IF( IPID.EQ.0 .OR. NCSIZE.LE.1 ) THEN
!       ________________________________________________________________
!       READ THE FILE ONE TIME IN FULL TO SIZE UP ITS CONTENT
!       ( TODO: REPLACE GOTO STATEMENTS BY WHILE STATEMENT )
        REWIND(IFIC)
        IDEB = 0
!       ________________________________________________________________
!       SKIP USELESS INFORMATION
!
 101    READ(IFIC,FMT='(A)',ERR=103,END=104) LIGNE
        IDEB = IDEB + 1
        GOTO 102
!
 103    CONTINUE
        WRITE(LU,*) 'ERROR WHILE READING THE SWMM INPUT FILE'
        WRITE(LU,*) 'PROBABLY A PROBLEM OF FORMAT'
        WRITE(LU,*) 'ANY WINDOWS CARRIAGE RETURNS ON UNIX OR LINUX'
        WRITE(LU,*) 'GUILTY LINE:'
        WRITE(LU,*) LIGNE
        CALL PLANTE(1)
        STOP
!
 104    CONTINUE
        WRITE(LU,*) 'ERROR WHILE READING THE SWMM INPUT FILE'
        WRITE(LU,*) 'END OF FILE REACHED BEFORE FINDING [COORDINATES]'
        CALL PLANTE(1)
        STOP
!
 102    CONTINUE
        IF( LIGNE(1:13).NE.'[COORDINATES]' ) GOTO 101
!       ________________________________________________________________
!       SKIP HEADER LIGNES
!
 111    READ(IFIC,FMT='(A)',ERR=103) LIGNE
        IDEB = IDEB + 1
        IF( LIGNE(1:2).EQ.';;' ) GOTO 111
!       ________________________________________________________________
!       COUNT NUMBER OF POINTS
!
        IDEB = IDEB - 1
        IFIN = IDEB
 121    READ(IFIC,FMT='(A)',ERR=103) LIGNE
        IFIN = IFIN + 1
!       THIS TEST IS AN ASSUMPTION
        IF( LIGNE(1:1).NE.' ' ) GOTO 121
        N_CTRLJCTS = IFIN - IDEB
!
      ENDIF ! ( IPID.EQ.0 .OR. NCSIZE.LE.1 )
      IF( NCSIZE.GE.1 ) N_CTRLJCTS = P_MAX( N_CTRLJCTS )
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     ALLOCATE MEMORY FOR TELEMAC
!
      ALLOCATE(OBS_SWM(N_CTRLJCTS))
      IF( IPID.EQ.0 .OR. NCSIZE.LE.1 ) THEN
        WRITE(*,130) N_CTRLJCTS
 130    FORMAT(/,1X,'NUMBER OF JUNCTIONS FOUND: ',I8)
      ENDIF
!
!     INITIALISE COORDINATES SO YOU CAN SUM THEM UP FOR ALL PROCESSORS
!
      DO ILIN = 1,N_CTRLJCTS
        OBS_SWM(ILIN)%GEO%CTRLS%CTRLX = 0.D0
        OBS_SWM(ILIN)%GEO%CTRLS%CTRLY = 0.D0
        OBS_SWM(ILIN)%TYPE = 0
      ENDDO
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     PARSE THE FILE ANOTHER TIME TO STORE ITS COORDIATES
!
      IF( IPID.EQ.0 .OR. NCSIZE.LE.1 ) THEN
!       ________________________________________________________________
!       SKIP HEADER FILE
!
        REWIND(IFIC)
        DO ILIN = 1,IDEB
          READ(IFIC,*)
        ENDDO
!       ________________________________________________________________
!       PARSE RELEVANT LIGNES
!
        DO ILIN = 1,N_CTRLJCTS
          READ(IFIC,FMT='(A)') LIGNE
!       ________________________________________________________________
!       FOR ONE ENTRY: PARSE NAME AND ASSOCIATED COORDINATES
!
          IFIN = 1
          IDEB = IFIN
!
!         IDENTIFY FIRST CHARACTER OF NAME
 202      IF((LIGNE(IDEB:IDEB).EQ.' '.OR.LIGNE(IDEB:IDEB).EQ.CHAR(9))
     &       .AND.IDEB.LT.SIZELIGN) THEN
            IDEB = IDEB + 1
            GOTO 202
          ENDIF
!         IDENTIFY LAST CHARACTER OF NAME
          IFIN = IDEB
 203      IF( LIGNE(IFIN:IFIN).NE.' '.AND.LIGNE(IFIN:IFIN).NE.CHAR(9)
     &       .AND.IFIN.LT.SIZELIGN) THEN
            IFIN = IFIN + 1
            GOTO 203
          ENDIF
!
          IF( IDEB.EQ.IFIN ) GOTO 240  ! IDEB .EQ. IFIN .EQ. SIZELIGN
!
          OBS_SWM(ILIN)%GEO%NAME = LIGNE(IDEB:IFIN-1)
          READ(LIGNE(IFIN:SIZELIGN),*,ERR=154)
     &      OBS_SWM(ILIN)%GEO%CTRLS%CTRLX,OBS_SWM(ILIN)%GEO%CTRLS%CTRLY
          WRITE(*,131) OBS_SWM(ILIN)%GEO%NAME(1:16),
     &      OBS_SWM(ILIN)%GEO%CTRLS%CTRLX,OBS_SWM(ILIN)%GEO%CTRLS%CTRLY
        ENDDO
!
 131    FORMAT(2X,'> ',A16,F13.2,F13.2)
        GOTO 240
!
 154    CONTINUE
        WRITE(LU,*) 'ERROR WHILE READING THE SWMM INPUT FILE'
        WRITE(LU,*) 'PROBABLY A PROBLEM OF FORMAT'
        WRITE(LU,*) 'I WAS PECTING A JUNCTION NAME AND TWO VALUES'
        WRITE(LU,*) 'GUILTY LINE:'
        WRITE(LU,*) LIGNE
        CALL PLANTE(1)
        STOP
!
 240    CONTINUE
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     PARSE THE FILE YET ANOTHER TIME TO STORE ITS JUNCTION TYPES
!
!       ________________________________________________________________
!       READ THE FILE ANOTHER TIME IN FULL TO IDENTIFY TYPES
        REWIND(IFIC)
        ITYP = 0
!       ________________________________________________________________
!       SKIP USELESS INFORMATION
!
 301    READ(IFIC,FMT='(A)',ERR=303,END=440) LIGNE
        GOTO 302
!
 303    CONTINUE
        WRITE(LU,*) 'ERROR WHILE READING THE SWMM INPUT FILE'
        WRITE(LU,*) 'PROBABLY A PROBLEM OF FORMAT'
        WRITE(LU,*) 'ANY WINDOWS CARRIAGE RETURNS ON UNIX OR LINUX'
        WRITE(LU,*) 'GUILTY LINE:'
        WRITE(LU,*) LIGNE
        CALL PLANTE(1)
        STOP
!
 302    CONTINUE
        IF( LIGNE(1:11).EQ.'[JUNCTIONS]' ) ITYP = 1
        IF( LIGNE(1:10).EQ.'[OUTFALLS]' ) ITYP = 2
        IF( LIGNE(1:10).EQ.'[DIVIDERS]' ) ITYP = 3
        IF( LIGNE(1:9).EQ.'[STORAGE]' ) ITYP = 4
        IF( ITYP.EQ.0 ) GOTO 301
!       ________________________________________________________________
!       SKIP HEADER LIGNES
!
 311    READ(IFIC,FMT='(A)',ERR=303) LIGNE
        IF( LIGNE(1:2).EQ.';;' ) GOTO 311
!       ________________________________________________________________
!       IDENTIFY NAMES FOUND
!
 321    READ(IFIC,FMT='(A)',ERR=303) LIGNE
!
!       FOR ONE ENTRY: PARSE NAME
        IFIN = 1
        IDEB = IFIN
!
!       IDENTIFY FIRST CHARACTER OF NAME
 402    IF((LIGNE(IDEB:IDEB).EQ.' '.OR.LIGNE(IDEB:IDEB).EQ.CHAR(9))
     &     .AND.IDEB.LT.SIZELIGN) THEN
          IDEB = IDEB + 1
          GOTO 402
        ENDIF
!       IDENTIFY LAST CHARACTER OF NAME ( TODO: USE A WHILE STATEMENT )
        IFIN = IDEB
 403    IF( LIGNE(IFIN:IFIN).NE.' '.AND.LIGNE(IFIN:IFIN).NE.CHAR(9)
     &     .AND.IFIN.LT.SIZELIGN) THEN
          IFIN = IFIN + 1
          GOTO 403
        ENDIF
!
        IF( IDEB.EQ.IFIN ) GOTO 440  ! IDEB .EQ. IFIN .EQ. SIZELIGN
!
        DO ILIN = 1,N_CTRLJCTS
          IF( TRIM(OBS_SWM(ILIN)%GEO%NAME).EQ.LIGNE(IDEB:IFIN-1) ) THEN
            OBS_SWM(ILIN)%TYPE = ITYP
          ENDIF
        ENDDO

!       THIS TEST IS AN ASSUMPTION
        IF( LIGNE(1:1).NE.' ' ) GOTO 321
!
        ITYP = 0
        GOTO 301
!
 440    CONTINUE
!
      ENDIF ! ( IPID.EQ.0 .OR. NCSIZE.LE.1 )
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     SHARE THE INFO AND INITIALISE VALUES FOR ALL JUNCTIONS
!
      DO ILIN = 1,N_CTRLJCTS
!
!       SHARE COORDINATES AND TYPES ACROSS ALL PROCESSORS
!
        IF( NCSIZE.GE.1 ) THEN
!
          OBS_SWM(ILIN)%GEO%CTRLS%CTRLX =
     &      P_SUM( OBS_SWM(ILIN)%GEO%CTRLS%CTRLX )
          OBS_SWM(ILIN)%GEO%CTRLS%CTRLY =
     &      P_SUM( OBS_SWM(ILIN)%GEO%CTRLS%CTRLY )
!
          OBS_SWM(ILIN)%TYPE = P_MAX( OBS_SWM(ILIN)%TYPE )
!
        ENDIF
!
!       WHAT SHOULD OTHERWISE BE DONE BY READ_FIC_OBS_SETTINGS
!
        OBS_SWM(ILIN)%GEO%OID = ILIN
        OBS_SWM(ILIN)%GEO%OBJ = ILIN
!
        OBS_SWM(ILIN)%OLAW = 1
        OBS_SWM(ILIN)%GEO%ALAX = 0.5D0
        OBS_SWM(ILIN)%GEO%NLAX = 5
        OBS_SWM(ILIN)%NPOND = ''
        OBS_SWM(ILIN)%GEO%PONDID = 0
!
        OBS_SWM(ILIN)%SHAPE = 0
        OBS_SWM(ILIN)%CWDTD = 1.D0
        OBS_SWM(ILIN)%SM = PI
        OBS_SWM(ILIN)%AM = PI/4.D0
!
        OBS_SWM(ILIN)%CW = 0.4D0
        OBS_SWM(ILIN)%CO = 0.5D0
!
        OBS_SWM(ILIN)%GEO%CTRLS%PD = .FALSE.
        OBS_SWM(ILIN)%GEO%CTRLS%CTRLR = -1.D0  ! CTRL IGNORED IF (-)
!
      ENDDO
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE READ_FIC_SWM_GEOMETRY
!
!======================================================================
!
!                       ***************************
                INTEGER FUNCTION FIND_IN_SWMM_NAMES
!                       ***************************
!
     &( NAME )
!
!**********************************************************************
! BIEF   V8P5
!**********************************************************************
!
!brief    Get the ID of a junction in SWMM knowing its NAME, and given
!           the oredered list of NAMES found in the INP file.
!         Return the index in the list if found.
!         Fail and STOP if NAME is not found.
!
!history  S.E.BOURBAN (EDF), DYLAN, CELINE, OLIVIA (YUANSUAN)
!+        20/01/2024
!+        V8P5
!+   First version for testing calls to SWMM in a stand alone mode.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| NAME    |-->| NAME OF THE JUNCTION AS DEFINED IN THE SWMM MODEL
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      CHARACTER(LEN=32) :: NAME
!
      INTEGER I_SWM,J
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!     _________________________________________________________________
!     LOOP OVER ALL GEO % NAMES IN THE SAME ORDER AS READ FROM INP FILE
!
      I_SWM = 0
      J = 0
      DO WHILE ( I_SWM.EQ.0 .AND. J.LT.N_CTRLJCTS )
        J = J + 1
        IF( NAME(1:32).EQ.OBS_SWM(J)%GEO%NAME(1:32) ) I_SWM = J
      ENDDO
!
      IF( I_SWM.EQ.0 ) THEN
        WRITE(LU,*) '/!\ FUNCTION FIND_IN_SWMM_NAMES'
        WRITE(LU,*) '    I COULD NOT FIND THE FOLLOWING NAME IN THE'
        WRITE(LU,*) '    LIST PROVIDED BY SWMM : ',NAME
        CALL PLANTE(1)
        STOP
      ENDIF
!
      FIND_IN_SWMM_NAMES = I_SWM
!
!----------------------------------------------------------------------
!
      RETURN
      END FUNCTION FIND_IN_SWMM_NAMES
!
!======================================================================
!
!                         ******************
                          SUBROUTINE MATCHUP
!                         ******************
!
     &( OID, MESH,IKLE,NELMAX )
!
!**********************************************************************
! BIEF   V8P5
!**********************************************************************
!
!brief    Check if a junction from SWMM is located within the domain.
!
!details
!+        If it is, it could be within one triangle, or along an edge
!+        between two traingles, or at a node, between a number of
!+        triangles. Parallelisation has to pick only one if possible.
!+        Coordinates of the obstacle are reset to that nearest point.
!
!history  S.E. BOURBAN (EDF R&D)
!+        20/06/2024
!+        V9P0
!+        Rewriting subroutine PROXIM, making it more generic for
!+        OBSTACLEs, in particular for the coupling with SWMM, so that
!+        nodes outside the domain are not necessarily crashing the
!+        simulation. This new method is also much simpler in parallel.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| OID            |-->| ID NUMBER OF THE OBSTACLE
!| MESH           |-->| 2D MESH, WHETHER IN 2D OR 3D
!| IKLE           |-->| CONNECTIVITY MATRIX OF THE MESH (SIZE NELEMx3)
!| NELMAX         |-->| JUST TO DIMENSION IKLE AS A 2D ARRAY
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER, INTENT(IN) :: OID, NELMAX
      TYPE(BIEF_MESH), INTENT(IN) :: MESH
      INTEGER, INTENT(IN) :: IKLE(NELMAX,*)
!
      INTEGER IELEM,IP,JPID
      DOUBLE PRECISION X1,X2,X3,Y1,Y2,Y3,A31,A12,A23,DP,DL,XP,YP
!
      INTRINSIC SQRT
!
!-----------------------------------------------------------------------
!
      XP = OBS_SWM(OID)%GEO%CTRLS%CTRLX
      YP = OBS_SWM(OID)%GEO%CTRLS%CTRLY
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     CHECKING JUNCTION WITHIN TRIANGLES
!
      DO IELEM = 1,MESH%NELEM
!
        X1 = MESH%X%R(IKLE(IELEM,1))
        X2 = MESH%X%R(IKLE(IELEM,2))
        X3 = MESH%X%R(IKLE(IELEM,3))
        Y1 = MESH%Y%R(IKLE(IELEM,1))
        Y2 = MESH%Y%R(IKLE(IELEM,2))
        Y3 = MESH%Y%R(IKLE(IELEM,3))
        A31=XP*Y3-YP*X3+X3*Y1-X1*Y3+X1*YP-XP*Y1
        A12=XP*Y1-YP*X1+X1*Y2-X2*Y1+X2*YP-XP*Y2
        A23=XP*Y2-YP*X2+X2*Y3-X3*Y2+X3*YP-XP*Y3
        IF( A31.GT.-1.D-6.AND.A12.GT.-1.D-6.AND.A23.GT.-1.D-6 ) EXIT
!
      ENDDO
!
!     IF YOU FOUND ONE SUCH TRIANGLE, PICK ONLY ONE AMONGST PROCESSORS
!
      JPID = -1
      IF( IELEM.LE.MESH%NELEM ) JPID = IPID
      IF( NCSIZE.GT.1 ) THEN
        JPID = P_MAX(JPID)
        IF( IPID.NE.JPID ) IELEM = MESH%NELEM + 1
      ENDIF
!
!     NOW GET TO THE CLOSEST NODE - ONLY ONE PROCESSOR IS USEFUL HERE
!
      IF( IELEM.LE.MESH%NELEM ) THEN
!
        DL = (XP-X1)**2 + (YP-Y1)**2
        IP = 1
        DP = (XP-X2)**2 + (YP-Y2)**2
        IF( DP.LT.DL ) THEN
          IP = 2
          DL = DP
        ENDIF
        DP = (XP-X3)**2 + (YP-Y3)**2
        IF( DP.LT.DL ) IP = 3
!
        OBS_SWM(OID)%GEO%CTRLS%PC = IKLE(IELEM,IP)
        XP = MESH%X%R(IKLE(IELEM,IP))
        YP = MESH%Y%R(IKLE(IELEM,IP))
!
      ELSE
        OBS_SWM(OID)%GEO%CTRLS%PC = 0
        XP = 0.D0
        YP = 0.D0
!
      ENDIF
!
!     SHARE THE INFORMATION ACROSS
!
      IF( NCSIZE.GT.1 ) THEN
        OBS_SWM(OID)%GEO%CTRLS%PC = P_MAX( OBS_SWM(OID)%GEO%CTRLS%PC )
        IF( OBS_SWM(OID)%GEO%CTRLS%PC.GT.0 ) THEN
          OBS_SWM(OID)%GEO%CTRLS%CTRLX = P_MAX(XP) + P_MIN(XP)
          OBS_SWM(OID)%GEO%CTRLS%CTRLY = P_MAX(YP) + P_MIN(YP)
        ENDIF
      ELSE
        IF( OBS_SWM(OID)%GEO%CTRLS%PC.GT.0 ) THEN
          OBS_SWM(OID)%GEO%CTRLS%CTRLX = XP
          OBS_SWM(OID)%GEO%CTRLS%CTRLY = YP
        ENDIF
      ENDIF
      OBS_SWM(OID)%GEO%CTRLS%CTRLR = 1.D-3
      OBS_SWM(OID)%GEO%CTRLS%PD = ( OBS_SWM(OID)%GEO%CTRLS%PC.GT.0 )
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE MATCHUP
!
!======================================================================
!
!                       ***************************
                        SUBROUTINE GET_SWM_FLOWSRCE
!                       ***************************
!
     &( GEO,VAR,SMH,FU,FV,SUMQ,GRAV,AT,LT,DT,NPOIN,ENTET )
!
!**********************************************************************
! BIEF   V8P4
!**********************************************************************
!
!brief    Set flow exchange to the applied junction, calling on
!+        GET_SWM_HYDRAULICS by the ID of junction.
!+        This subroutine will be called multiple times in OBSTACLES.
!
!history  S.E.BOURBAN (EDF R&D), D.TINGYU, Z.YUE, Z.LU (YUANSUAN)
!+        08/08/2024
!+        V9P0
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| GEO      |<->| GEOMETRY ASSOCIATED TO AN OBSTACLE
!| VAR      |<->| TELEMAC VARIABLES ASSOCIATED TO AN OBSTACLE
!| SMH      |<->| SOURCE TERM FOR THE CONTINUITY EQUATION
!| FU       |<->| SOURCE TERM FOR THE U-MOMENTUM EQUATION
!| FV       |<->| SOURCE TERM FOR THE V-MOMENTUM EQUATION
!| SUMQ     |<->| SUM OF ALL SOURCE/SINK TERMS WITHIN EACH MESH NODE
!| GRAV     |-->| GRAVITATIONAL CONSTANT
!| AT       |-->| CURRENT TIME IN SECONDS
!| DT       |-->| TIME STEP IN SECONDS
!| LT       |-->| CURRENT TIME ITERATION (FROM 0 AT THE START)
!| NPOIN    |-->| NUMBER OF NODES IN THE 2D MESH
!| ENTETE   |-->| WHETHER OR NOT TO PARTICIPATE IN THE PRINTOUT LISTING
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      TYPE(OBJ_OBSTACLE), INTENT(INOUT) :: GEO
      TYPE(OBJ_VARIABLES), INTENT(INOUT) :: VAR
      INTEGER, INTENT(IN) :: NPOIN,LT
      LOGICAL, INTENT(IN) :: ENTET
      DOUBLE PRECISION, INTENT(IN) :: AT,DT, GRAV
      DOUBLE PRECISION, INTENT(INOUT) :: FU(NPOIN),FV(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: SMH(NPOIN),SUMQ(NPOIN)
!
      INTEGER PC,NT,JPOIN,KPOIN,IMATE
      DOUBLE PRECISION HS,US,VS,UVS,QIJ, OVERFLW
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      NT = GEO%NPOIN
      JPOIN = 0
      KPOIN = 0
!
!     _________________________________________________________________
!
!     ~~~> JUNCTION NODE LEVELS AND DYNAMIC LOADS
      PC = GEO%CTRLS%PC
      IF( PC.EQ.0 ) THEN
        HS = OBS_PND(GEO%PONDID(1))%WLVL
        US = 0.D0
        VS = 0.D0
      ELSE
        HS = S_SMOOTH( PC,VAR%H,NT,GEO )
!     GIVE SWMM WATER DEPTH TO CALCULATE THE FLOWSOURCE
!     &    + S_SMOOTH( PC,VAR%Z(1,1),NT,GEO )
        US = S_SMOOTH( PC,VAR%U,NT,GEO )
        VS = S_SMOOTH( PC,VAR%V,NT,GEO )
      ENDIF
!
      HS = MAX( HS,0.D0 )
      UVS = ( US**2+VS**2 )/( 2.D0*GRAV )
!
!     _________________________________________________________________
!
!     ~~~> TARGET DISCHARGE TO SWMM
      QIJ = GET_SWM_HYDRAULICS( AT,LT,GRAV,GEO%OBJ,DT,HS )
!
!     ~~~> MAXIMUM ALLOWED
      IF( PC.EQ.0 ) THEN
        QIJ = MIN( QIJ, OBS_PND(GEO%PONDID(1))%SUMV/DT )
      ELSE
        QIJ = MIN( QIJ, GEO%MATES(1)%SUMA*HS/DT )
      ENDIF
      QIJ = MAX( QIJ,0.D0 )
!
!     ~~~> TEMPORAL RELAXATION
      QIJ = T_SMOOTH( QIJ,0,'Q  ',GEO )
!
!     ~~~> OVERFLOW DISCHARGE FROM SWMM
      OVERFLW = 0.D0
#if defined HAVE_SWMM
      IF( IPID.EQ.0 .OR. NCSIZE.LE.1 )
     &  OVERFLW = GET_OVERFLOW(OBS_SWM(GEO%OBJ)%SID)/(FT**3)
      IF( NCSIZE.GE.1 ) OVERFLW = P_SUM( OVERFLW )
!
!     ~~~> FINAL RETURN DISCHARGE TO SWMM
      IF( IPID.EQ.0 .OR. NCSIZE.LE.1 ) THEN
        CALL SET_INFLOW( OBS_SWM(GEO%OBJ)%SID,QIJ*(FT**3) )
      ENDIF
#endif
!
!     ~~~> FINAL DISCHARGE TO TELEMAC
      QIJ = OVERFLW - QIJ
      IF( ABS(QIJ).LT.1.D-13 ) RETURN
!
!     _________________________________________________________________
!
!     ~~~> APPLY CHANGES TO THE CONTINUITY SOURCE TERMS
      IF( PC.EQ.0 ) THEN
        OBS_PND(GEO%PONDID(1))%SUMV =
     &    OBS_PND(GEO%PONDID(1))%SUMV + QIJ*DT
      ELSE
        DO KPOIN = 1,GEO%MATES(1)%DIMS
          IMATE = GEO%MATES(1)%S(KPOIN)
          IF( GEO%IPID(IMATE).EQ.IPID ) THEN
            JPOIN = GEO%IPOIN(IMATE)
            SMH(JPOIN) = SMH(JPOIN) + QIJ / GEO%MATES(1)%SUMA
          ENDIF
        ENDDO
      ENDIF
!
!     _________________________________________________________________
!
!     ~~~> APPLY CHANGES TO THE MOMENTUM SOURCE TERMS
!
!     ~~~> SUMS UP FOR WRITE UP
!
      IF( ENTET ) THEN
        WRITE(LU,4020) GEO%NAME(1:8),QIJ
      ENDIF
4020  FORMAT(10X,'DISCHARGE THROUGH ',A12,': ', G16.7 ,' M3/S')

!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_SWM_FLOWSRCE
!
!======================================================================
!
      END MODULE OBS_SWMM
