!                          ***************
                           MODULE OBS_SWMM
!                          ***************
!
!**********************************************************************
! BIEF   V8P5
!**********************************************************************
!
!brief
!+      Principal module to interface with SWMM from the US-EPA.
!
!history  S.E.BOURBAN (EDF), DYLAN, CELINE, OLIVIA (YUANSUAN)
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
      USE BIEF_DEF !, ONLY : IPID, MESH ...
      USE OBS_GEOMETRY, ONLY :
     &  OBJ_OBSTACLE, OBJ_JUNCTION, OBJ_VARIABLES, S_SMOOTH, T_SMOOTH
!
      IMPLICIT NONE
!
!======================================================================
!
!     STRUCTURE OBJ_SWMM
!      > KWORD and parameters, GEO, VAR and JCT
!
!----------------------------------------------------------------------
!
      TYPE OBJ_SWMM
!
        INTEGER :: OLAW = 1
        DOUBLE PRECISION :: ALPHA = 0.4D0
        CHARACTER(LEN=32) :: NPOND = '                                '
!
        INTEGER :: NWORD = 6
        CHARACTER(LEN=32) :: KWORD(6) = (/
     &    'TYPE OF HYDRAULIC LAW           ' ,    !  1: OLAW
     &    'DISCHARGE COEFFICIENT           ' ,    !  2: ALPHA
     &    'TIME RELAXATION FACTOR          ' ,    !  3: GEO%ALAX
     &    'NUMBER OF RELAXATION STEPS      ' ,    !  4: GEO%NLAX
     &    'DISTANCE OF INFLUENCE           ' ,    !  5: GEO%EINF
     &    'NAME OF THE PAIRED STORAGE POND ' /)   !  6: NPOND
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
!======================================================================
!
      CONTAINS
!
!======================================================================
!
!                    ********************************
                     SUBROUTINE READ_FIC_SWM_SETTINGS
!                    ********************************
!
     &( IFIC,J,IERR )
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
!| IERR    |<--| ERROR CODE IN CASE OF TROUBLES
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER, INTENT(IN) ::  IFIC, J
      INTEGER, INTENT(INOUT) :: IERR
      INTEGER I, K, K0, K1, K2, K3, K4, K5
!
      CHARACTER*2500 STRING
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!     _________________________________________________________________
!     DEFAULT VALUES ARE SET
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
      CALL MAJUS(STRING)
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
        READ(STRING(K3:K4),*) OBS_SWM(J)%OLAW
      ELSEIF( K.EQ.2 ) THEN
        READ(STRING(K3:K4),*) OBS_SWM(J)%ALPHA
      ELSEIF( K.EQ.3 ) THEN
        READ(STRING(K3:K4),*) OBS_SWM(J)%GEO%ALAX
      ELSEIF( K.EQ.4 ) THEN
        READ(STRING(K3:K4),*) OBS_SWM(J)%GEO%NLAX
      ELSEIF( K.EQ.5 ) THEN
        READ(STRING(K3:K4),*) OBS_SWM(J)%GEO%EINF
      ELSEIF( K.EQ.6 ) THEN
        READ(STRING(K3:K4),*) OBS_SWM(J)%NPOND
      ELSE
        BACKSPACE(IFIC)
        RETURN
      ENDIF
!
      GOTO 100
!
 201  CONTINUE
      IERR = -1
!
!----------------------------------------------------------------------
!
      RETURN
      END
!
!======================================================================
!
!                    ********************************
                     SUBROUTINE READ_FIC_SWM_GEOMETRY
!                    ********************************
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
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
      INTEGER, INTENT(IN) :: IFIC
!
      INTEGER, PARAMETER :: SIZELIGN = 30000
      CHARACTER(LEN=SIZELIGN) :: LIGNE
      INTEGER :: IDEB,IFIN,ILIN
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     GET THE NUMBER OF SWMM NODES
!
!     __________________________________________________________________
!     READ THE FILE ONE TIME IN FULL TO SIZE UP ITS CONTENT
!     ( TODO: REPLACE GOTO STATEMENTS BY WHILE STATEMENT )
      REWIND(IFIC)
      IDEB = 0
!     __________________________________________________________________
!     SKIP USELESS INFORMATION
!
 101  READ(IFIC,FMT='(A)',ERR=103,END=104) LIGNE
      IDEB = IDEB + 1
      GOTO 102
!
 103  CONTINUE
      WRITE(LU,*) 'ERROR WHILE READING THE SWMM INPUT FILE'
      WRITE(LU,*) 'PROBABLY A PROBLEM OF FORMAT'
      WRITE(LU,*) 'ANY WINDOWS CARRIAGE RETURNS ON UNIX OR LINUX'
      WRITE(LU,*) 'GUILTY LINE:'
      WRITE(LU,*) LIGNE
      CALL PLANTE(1)
      STOP
!
 104  CONTINUE
      WRITE(LU,*) 'ERROR WHILE READING THE SWMM INPUT FILE'
      WRITE(LU,*) 'END OF FILE REACHED BEFORE FINDING [COORDINATES]'
      CALL PLANTE(1)
      STOP
!
 102  CONTINUE
      IF( LIGNE(1:13).NE.'[COORDINATES]' ) GOTO 101
!     __________________________________________________________________
!     SKIP HEADER LIGNES
!
 111  READ(IFIC,FMT='(A)',ERR=103) LIGNE
      IDEB = IDEB + 1
      IF( LIGNE(1:2).EQ.';;' ) GOTO 111
!     __________________________________________________________________
!     COUNT NUMBER OF POINTS
!
      N_CTRLJCTS = -1
      IDEB = IDEB - 1
      IFIN = IDEB
 121  READ(IFIC,FMT='(A)',ERR=103) LIGNE
      IFIN = IFIN + 1
!     THIS TEST IS EN ASSUMPTION
      IF( LIGNE(1:1).NE.' ' ) GOTO 121
      N_CTRLJCTS = IFIN - IDEB
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     ALLOCATE MEMORY FOR TELEMAC
!
      ALLOCATE(OBS_SWM(N_CTRLJCTS))
      WRITE(*,130) N_CTRLJCTS
 130  FORMAT(/,1X,'NUMBER OF JUNCTIONS FOUND: ',I8)
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     PARSE THE FILE ANOTHER TIME TO STORE ITS COORDIATES
!
!     __________________________________________________________________
!     SKIP HEADER FILE
!
      REWIND(IFIC)
      DO ILIN = 1,IDEB
        READ(IFIC,*)
      ENDDO
!     __________________________________________________________________
!     PARSE RELEVANT LIGNES
!
      DO ILIN = 1,N_CTRLJCTS
        READ(IFIC,FMT='(A)') LIGNE
!     __________________________________________________________________
!     FOR ONE ENTRY: PARSE NAME AND ASSOCIATED COORDINATES
!
        IFIN = 1
        IDEB = IFIN
!
!       IDENTIFY FIRST CHARACTER OF NAME
 202    IF((LIGNE(IDEB:IDEB).EQ.' '.OR.LIGNE(IDEB:IDEB).EQ.CHAR(9))
     &     .AND.IDEB.LT.SIZELIGN) THEN
          IDEB = IDEB + 1
          GOTO 202
        ENDIF
!       IDENTIFY LAST CHARACTER OF NAME ( TODO: USE A WHILE STATEMENT )
        IFIN = IDEB
 203    IF( LIGNE(IFIN:IFIN).NE.' '.AND.LIGNE(IFIN:IFIN).NE.CHAR(9)
     &     .AND.IFIN.LT.SIZELIGN) THEN
          IFIN = IFIN + 1
          GOTO 203
        ENDIF
!
        IF( IDEB.EQ.IFIN ) GOTO 240  ! IDEB .EQ. IFIN .EQ. SIZELIGN
!
!        OBS_SWM(ILIN)%GEO%NAME = '                '
!        OBS_SWM(ILIN)%GEO%NAME(1:IFIN-IDEB+1) = LIGNE(IDEB:IFIN-1)
        OBS_SWM(ILIN)%GEO%NAME = LIGNE(IDEB:IFIN-1)
!###> SEB@EDF: OPTION TO CALL MAJUS(OBS_SWM(ILIN)%GEO%NAME)
!     BUT BETTER NOT CHANGE THIS NOW, AND JUST COMPARE MAJUS
!###< SEB@EDF
        READ(LIGNE(IFIN:SIZELIGN),*,ERR=154)
     &    OBS_SWM(ILIN)%GEO%CTRLS%CTRLX,OBS_SWM(ILIN)%GEO%CTRLS%CTRLY
        WRITE(*,131) OBS_SWM(ILIN)%GEO%NAME(1:16),13,
     &    OBS_SWM(ILIN)%GEO%CTRLS%CTRLX,OBS_SWM(ILIN)%GEO%CTRLS%CTRLY
!     __________________________________________________________________
!     WHAT SHOULD OTHERWISE BE DONE BY READ_FIC_OBS_SETTINGS
!
        OBS_SWM(ILIN)%GEO%OID = ILIN
        OBS_SWM(ILIN)%GEO%OBJ = ILIN
        OBS_SWM(ILIN)%GEO%NLAX = 4
        OBS_SWM(ILIN)%GEO%ALAX = 0.95D0
        OBS_SWM(ILIN)%GEO%ISPOND = .FALSE.
!
      ENDDO
!
 131  FORMAT(2X,'> ',A16,I8,F13.2,F13.2)
 154  CONTINUE    ! MANAGE ERROR OF FORMAT
!
 240  CONTINUE
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     FINISH SETTING DEFAULTS FOR ALL JUNCTIONS
!
!     > WHAT SHOULD OTHERWISE BE DONE BY READ_FIC_OBS_SETTINGS
      DO ILIN = 1,N_CTRLJCTS
        OBS_SWM(ILIN)%GEO%OID = ILIN
        OBS_SWM(ILIN)%GEO%OBJ = ILIN
        OBS_SWM(ILIN)%GEO%NLAX = 4
        OBS_SWM(ILIN)%GEO%ALAX = 0.95D0
        OBS_SWM(ILIN)%GEO%ISPOND = .FALSE.
      ENDDO
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE READ_FIC_SWM_GEOMETRY
!
!======================================================================
!
!                      ***************************
               INTEGER FUNCTION FIND_IN_SWMM_NAMES
!                      ***************************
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
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!!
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
      DO WHILE ( I_SWM.EQ.0 .AND. J.LE.N_CTRLJCTS )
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
      END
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
      INTEGER P_IMAX
      DOUBLE PRECISION P_DMAX,P_DMIN
      EXTERNAL P_IMAX,P_DMAX,P_DMIN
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
        JPID = P_IMAX(JPID)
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
        OBS_SWM(OID)%GEO%CTRLS%PD = .TRUE.
        XP = MESH%X%R(IKLE(IELEM,IP))
        YP = MESH%Y%R(IKLE(IELEM,IP))
!
      ELSE
        OBS_SWM(OID)%GEO%CTRLS%PC = 0
        OBS_SWM(OID)%GEO%CTRLS%PD = .FALSE.
!
      ENDIF
!
!     SHARE THE INFORMATION ACROSS
!
      IF( NCSIZE.GT.1 ) THEN
        OBS_SWM(OID)%GEO%CTRLS%PC = P_IMAX( OBS_SWM(OID)%GEO%CTRLS%PC )
        IF( OBS_SWM(OID)%GEO%CTRLS%PC.GT.0 ) THEN
          OBS_SWM(OID)%GEO%CTRLS%PD = .TRUE.
          OBS_SWM(OID)%GEO%CTRLS%CTRLX = P_DMAX(XP) + P_DMIN(XP)
          OBS_SWM(OID)%GEO%CTRLS%CTRLY = P_DMAX(YP) + P_DMIN(YP)
        ELSE
          OBS_SWM(OID)%GEO%CTRLS%PD = .FALSE.
        ENDIF
      ELSE
        IF( OBS_SWM(OID)%GEO%CTRLS%PC.GT.0 ) THEN
          OBS_SWM(OID)%GEO%CTRLS%PD = .TRUE.
          OBS_SWM(OID)%GEO%CTRLS%CTRLX = XP
          OBS_SWM(OID)%GEO%CTRLS%CTRLY = YP
        ELSE
          OBS_SWM(OID)%GEO%CTRLS%PD = .FALSE.
        ENDIF
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
!
!======================================================================
!
      END MODULE OBS_SWMM
