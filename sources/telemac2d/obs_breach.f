!                         *****************
                          MODULE OBS_BREACH
!                         *****************
!
!***********************************************************************
! BIEF   V9P1
!***********************************************************************
!
!brief    Module containing all subroutines to deal with obstacles
!+        defined as masked or porous areas through which fluxes
!+        are computed or controlled.
!
!history  S.E. BOURBAN (EDF R&D)
!+        01/02/2021
!+        V9P1
!+        Initial implementation.
!+        This work is inspired from work done at HRW by M.S. TURNBULL
!+        together with S.E. BOURBAN
!
!details
!+       One polyline can be used by multiple obstacle definitions
!+         for instance if weirs of different crests are placed
!+         within the same barrier.
!+       Only one polyline can be used to mask an aera.
!+       The upstream and downstream sides of a polyline depend on
!+         the orientation of the polyline - upstream is on the right
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
      USE BIEF_DEF, ONLY : IPID,BIEF_OBJ
      USE OBS_POND
      USE OBS_GEOMETRY, ONLY :
     &  OBJ_OBSTACLE,OBJ_VARIABLES,S_SMOOTH,T_SMOOTH
!
      IMPLICIT NONE
!
!=======================================================================
!
!       1) TYPES OF STRUCTURES
!
!     NOTE:
!
!-----------------------------------------------------------------------
!
      TYPE OBJ_BREACH
!
!       "Number of breaches":
!         AUTOMATICALLY COMPUTED GIVEN A NUMBER OF POLYGONS
!       "Width of the polygon defining the breaches (in m)":
!         THIS COULD EITHER BE DEFINED BY EPAI ON THE POLYGON
!         OR BY THE DEPTH AT WHICH THE BREACH IS WITHIN THE DYKE
!         IN COMBINATION WITH THE LATERAL EXPANSION OF THE BREACH
!       "Option for the breaching initiation (from 1 to 3)":
!         OINI = TO BE ASSOCIATED WITH THE APPROPRIATE CODE
!       If the option of breaching initiation is at a given time
!       (option 1): "breach opening moment (in seconds)":
!         ATINI = TO BE ASSOCIATED WITH THE APPROPRIATE CODE
!       If option of breaching initiation corresponds to controlling
!       water level of breach with global node (option 3):
!       "number of global node controlling the breach":
!         AUTOMATICALLY COMPUTED UPSTREAM OF THE POLYGON
!       "control level of the breach (in m)":
!         SLINI = TO BE ASSOCIATED WITH THE APPROPRIATE CODE
!       "Duration of the breaching process (in s)":
!         DURATION = TO BE ASSOCIATED WITH THE APPROPRIATE CODE
!       "Option for lateral growth (from 1 to 10)":
!         OLAT = TO BE ASSOCIATED WITH THE APPROPRIATE CODE
!       "Final bottom altitude of the breach (in m)":
!         ZFEND = TO BE ASSOCIATED WITH THE APPROPRIATE CODE
!       "Number of points of the polyline defining the breach" and
!       "Description of the polyline (points with x and y coordinates)"
!         PROVIDED THROUGH THE SHAPE FILE
!
        INTEGER OLAW,OINI,OLAT
        DOUBLE PRECISION ATINI,SLINI,POSITION,DURATION,ZFEND
        CHARACTER(LEN=32) NPOND(2)
!
        INTEGER :: NWORD = 13
        CHARACTER(LEN=32) :: KWORD(13) = (/
     &    'TYPE OF HYDRAULIC LAW           ' ,    !  1: OLAW
     &    'OPTION FOR BREACH INITIATION    ' ,    !  2: OINI
     &    'TRIGGER TIME FOR BREACH         ' ,    !  3: ATINI
     &    'TRIGGER WATER LEVEL FOR BREACH  ' ,    !  4: SLINI
     &    'POSITION OF BREACH INITIATION   ' ,    !  5: POSITION
     &    'DURATION OF BREACH PROCESS      ' ,    !  6 DURATION
     &    'OPTION FOR LATERAL GROWTH       ' ,    !  7: OLAT
     &    'TARGET DEPTH FOR BREACH         ' ,    !  8: ZFEND
     &    'TIME RELAXATION FACTOR          ' ,    !  9: GEO%ALAX
     &    'NUMBER OF RELAXATION STEPS      ' ,    ! 10: GEO%NLAX
     &    'DISTANCE OF INFLUENCE           ' ,    ! 11: GEO%EINF
     &    'NAME OF THE PAIRED STORAGE POND ' ,    ! 12: NPOND(2)
     &    'TYPE OF IMPLEMENTATION          ' /)   ! 13: GEO%OMSK
!
        TYPE(OBJ_OBSTACLE) :: GEO
        TYPE(OBJ_VARIABLES) :: VAR
!
      END TYPE OBJ_BREACH
!
!=======================================================================
!
!       2) COMMON VARIABLES
!
!     NOTE:
!
!-----------------------------------------------------------------------
!
      INTEGER :: N_BREACHES = 0
      TYPE(OBJ_BREACH), ALLOCATABLE, DIMENSION(:) :: OBS_BRC
!
!=======================================================================
!
      CONTAINS
!
!=======================================================================
!
!                        ***************************
        DOUBLE PRECISION FUNCTION GET_BRC_HYDRAULICS
!                        ***************************
     &( AT,LT,GRAV,J,SL1,SL2,LD1,LD2 )
!
!***********************************************************************
! BIEF   V9P1
!***********************************************************************
!
!brief    Hydraulics' laws applicable to bridges.
!
!history  S.E. BOURBAN (EDF R&D)
!+        20/06/2023
!+        V9P1
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| AT            |-->| CURRENT TIME IN SECOND
!| LT            |-->| CURRENT TIME ITERATION (FROM 0 AT THE START)
!| GRAV          |-->| GRAVITY
!| J             |-->| OBSTACLE J
!| SL1,SL2       |-->| WATER LEVEL ON EITHER SIDE OF THE OBSTACLE
!| LD1,LD2       |-->| DYNAMIC LOAD ON EITHER SIDE OF THE OBSTACLE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: LT,J
      DOUBLE PRECISION, INTENT(IN) :: AT,GRAV,SL1,SL2,LD1,LD2
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!-----------------------------------------------------------------------
!
!
!-----------------------------------------------------------------------
!
      RETURN
      END FUNCTION GET_BRC_HYDRAULICS
!
!=======================================================================
!
!                     ********************************
                      SUBROUTINE READ_FIC_BRC_SETTINGS
!                     ********************************
!
     &( IFIC,J )
!
!***********************************************************************
! BIEF   V9P1
!***********************************************************************
!
!brief    Set a default value for all parameters defining the obstacle
!+        (see DICO in the module declaration above).
!+        Then reads and sets these with the values read from the user
!+        file : FILE OF SETTINGS FOR THE OBSTACLES
!
!history  S.E. BOURBAN (EDF R&D)
!+        01/02/2021
!+        V9P1
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| IFIC    |-->| UNIT DEFINING FILE OF SETTINGS FOR THE OBSTACLES
!| J       |-->| ID NUMBER OF THE OBSTACLE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: IFIC,J
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,K,K0,K1,K2,K3,K4,K5
      CHARACTER(LEN=2500) :: STRING
!
!-----------------------------------------------------------------------
!     _________________________________________________________________
!     SET DEFAULT VALUES
!
      OBS_BRC(J)%OLAW = 1
      OBS_BRC(J)%OINI = 1
      OBS_BRC(J)%ATINI = 0.D0
      OBS_BRC(J)%SLINI = 0.D0
      OBS_BRC(J)%POSITION = 0.5D0
      OBS_BRC(J)%DURATION = 86400.D0
      OBS_BRC(J)%OLAT = 1
      OBS_BRC(J)%ZFEND = 0.D0
      OBS_BRC(J)%GEO%ALAX = 0.95D0
      OBS_BRC(J)%GEO%NLAX = 4
      OBS_BRC(J)%GEO%EINF = OBS_BRC(J)%GEO%EPAI
      OBS_BRC(J)%NPOND = ''
      OBS_BRC(J)%GEO%PONDID = 0
!     GEO%OMSK IS EITHER 1:MASK // 2:POROUS // 3:BATHY // 5:HYDRO
      OBS_BRC(J)%GEO%OMSK = 3
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     _________________________________________________________________
!     READ NUMBER OF OBSTACLES FOR MEMORY ALLOCATION
!
 100  CONTINUE
!
      READ(IFIC,'(A)',END=201) STRING
      CALL MAJUS(STRING)
!
      K1 = VERIFY(STRING, ' ')
      IF(K1.EQ.0) THEN
        GO TO 100
      ELSEIF(STRING(K1:K1).EQ.'#') THEN
        GO TO 100
      ENDIF
!     _________________________________________________________________
!     PARSE SIZES OF ( KEYWORD : VALUE )
!
!     STRIP SPACES
      K4 = VERIFY(STRING, ' ', BACK=.TRUE.)
!     MOVE TO THE COLUMN SYMBOL
      K0 = MAX(INDEX(STRING(K1:K4), ':'),
     &         INDEX(STRING(K1:K4), '=')) + K1-1
!     STRIP TO THE END OF THE FIRST KEYWORD
      K2 = VERIFY(STRING(K1:K0-1), ' ',BACK=.TRUE.) + K1-1
!     MOVE AFTER THE COLUMN SYMBOL
      K3 = VERIFY(STRING(K0+1:K4), ' ') + K0
!     _________________________________________________________________
!     FIND THE ASSOCIATED KEYWORD
!
      K = 0
      DO I=1,OBS_BRC(J)%NWORD
        K5 = VERIFY(OBS_BRC(J)%KWORD(I), ' ', BACK=.TRUE.)
        IF(OBS_BRC(J)%KWORD(I)(1:K5).EQ.STRING(K1:K2)) THEN
          K = I
        ENDIF
      ENDDO
!     _________________________________________________________________
!     SET THE VALUE OF THAT KEYWORD
!
      IF(K.EQ.1) THEN
        READ(STRING(K3:K4),*) OBS_BRC(J)%OLAW
      ELSEIF(K.EQ.2) THEN
        READ(STRING(K3:K4),*) OBS_BRC(J)%OINI
      ELSEIF(K.EQ.3) THEN
        READ(STRING(K3:K4),*) OBS_BRC(J)%ATINI
      ELSEIF(K.EQ.4) THEN
        READ(STRING(K3:K4),*) OBS_BRC(J)%SLINI
      ELSEIF(K.EQ.5) THEN
        READ(STRING(K3:K4),*) OBS_BRC(J)%POSITION
      ELSEIF(K.EQ.6) THEN
        READ(STRING(K3:K4),*) OBS_BRC(J)%DURATION
      ELSEIF(K.EQ.7) THEN
        READ(STRING(K3:K4),*) OBS_BRC(J)%OLAT
      ELSEIF(K.EQ.8) THEN
        READ(STRING(K3:K4),*) OBS_BRC(J)%ZFEND
      ELSEIF(K.EQ.9) THEN
        READ(STRING(K3:K4),*) OBS_BRC(J)%GEO%ALAX
      ELSEIF(K.EQ.10) THEN
        READ(STRING(K3:K4),*) OBS_BRC(J)%GEO%NLAX
      ELSEIF(K.EQ.11) THEN
        READ(STRING(K3:K4),*) OBS_BRC(J)%GEO%EINF
      ELSEIF(K.EQ.12) THEN
!       PARSE ARRAY OF ';'-SEPARATED STRINGS
!       1. COUNT ';' AND REPLACE BY SPACES
        STRING(K4+1:K4+1) = ';'
        I = 1
        K2 = INDEX(STRING(1:K4+1), ';', BACK=.TRUE.)
        K1 = INDEX(STRING(K3:K4+1), ';') + K3 - 1
        K0 = K1
        IF(K1.LT.K2) THEN
          I = I + 1
          STRING(K1:K1) = ' '
          K0 = INDEX(STRING(K1+1:K4+1), ';') + K1
        ENDIF
        IF(K0.LT.K2) GOTO 101
        K1 = VERIFY(STRING(K1:K4), ' ') + K1-1
!       2. READ SINGLE OR PAIRED VALUES
        IF(I.EQ.1) THEN
!         STILL TO CHECK WHICH ONE
          OBS_BRC(J)%NPOND(1)(1:) = TRIM(STRING(K3:K4))
          OBS_BRC(J)%GEO%PONDID = -1
        ELSE
!         BOTH ARE PONDS
          OBS_BRC(J)%NPOND(1)(1:) = TRIM(STRING(K3:K1-1))
          OBS_BRC(J)%NPOND(2)(1:) = TRIM(STRING(K1:K4))
          OBS_BRC(J)%GEO%PONDID = -2
        ENDIF
      ELSEIF(K.EQ.13) THEN
        READ(STRING(K3:K4),*) OBS_BRC(J)%GEO%OMSK
      ELSE
        GOTO 201
      ENDIF
!
      GOTO 100
!
 101  CONTINUE
      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_CVT_SETTINGS'
      WRITE(LU,*) '    THE BREACH DEFINITION IS EXPECTING SINGLE'
      WRITE(LU,*) '    OR PAIRED VALUES, WHICH IS NOT THE CASE FOR'
      WRITE(LU,*) '    THIS KEYWORD : ',STRING(K3:K4)
      CALL PLANTE(1)
      STOP
!
 201  CONTINUE
      BACKSPACE(IFIC)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
!
!=======================================================================
!
!                       ***************************
                        SUBROUTINE GET_BRC_FLOWRATE
!                       ***************************
!
     &( GEO,VAR,SMH,FU,FV,SUMQ,GRAV,AT,LT,DT,NPOIN,ENTET )
!
!***********************************************************************
! BIEF   V9P1
!***********************************************************************
!
!brief   Set the 1D flow transfer through all PAIRs, calling on
!+        GET_BRC_HYDRAULICS multiple times.
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V9P1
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
!| LT       |-->| CURRENT TIME ITERATION (FROM 0 AT THE START)
!| DT       |-->| TIME STEP IN SECONDS
!| NPOIN    |-->| NUMBER OF NODES IN THE 2D MESH
!| ENTET    |-->| WHETHER OR NOT TO PARTICIPATE IN THE PRINTOUT LISTING
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(OBJ_OBSTACLE), INTENT(INOUT) :: GEO
      TYPE(OBJ_VARIABLES), INTENT(INOUT) :: VAR
      INTEGER, INTENT(IN) :: NPOIN,LT
      LOGICAL, INTENT(IN) :: ENTET
      DOUBLE PRECISION, INTENT(IN) :: AT,DT,GRAV
      DOUBLE PRECISION, INTENT(INOUT) :: FU(NPOIN),FV(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: SMH(NPOIN),SUMQ(NPOIN)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!      INTEGER I,N1,N2,NE,IP
!
!-----------------------------------------------------------------------
!
!     _________________________________________________________________
!
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_BRC_FLOWRATE
!
!=======================================================================
!
!                       ***************************
                        SUBROUTINE GET_BRC_TRACRATE
!                       ***************************
!
     &( GEO,VAR,TSCEXP,DT,SUMQ,NPOIN,ENTET )
!
!***********************************************************************
! BIEF   V9P1
!***********************************************************************
!
!brief    Set the 1D tracer transfer through all PAIRs, given a
!+        computed flow by GET_BRC_FLOWRATE.
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V9P1
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| GEO      |<->| GEOMETRY ASSOCIATED TO AN OBSTACLE
!| VAR      |<->| TELEMAC VARIABLES ASSOCIATED TO AN OBSTACLE
!| TSCEXP   |<->| SOURCE TERM FOR THE TRACER CONSERVATION EQUATION
!| DT       |-->| TIME STEP IN SECONDS
!| SUMQ     |-->| SUM OF ALL SOURCE/SINK TERMS WITHIN EACH MESH NODE
!| NPOIN    |-->| NUMBER OF NODES IN THE 2D MESH
!| ENTET    |-->| WHETHER OR NOT TO PARTICIPATE IN THE PRINTOUT LISTING
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(OBJ_OBSTACLE), INTENT(INOUT) :: GEO
      TYPE(OBJ_VARIABLES), INTENT(INOUT) :: VAR
      INTEGER, INTENT(IN) :: NPOIN
      LOGICAL, INTENT(IN) :: ENTET
      DOUBLE PRECISION, INTENT(IN)  :: DT
      DOUBLE PRECISION, INTENT(IN)  :: SUMQ(NPOIN)
      TYPE(BIEF_OBJ), INTENT(INOUT) :: TSCEXP
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!      INTEGER I,N1,N2,NE,IP
!
!-----------------------------------------------------------------------
!
!     _________________________________________________________________
!
!
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_BRC_TRACRATE
!
!=======================================================================
!
!                       ***************************
                        SUBROUTINE SET_BRC_APERTURE
!                       ***************************
!
     &( GEO,VAR,DT,HPROP,NPOIN,ENTET )
!
!***********************************************************************
! BIEF   V9P1
!***********************************************************************
!
!brief
!
!history  S.E.BOURBAN (EDF R&D)
!+        21/08/2024
!+        V9P1
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| GEO      |<->| GEOMETRY ASSOCIATED TO AN OBSTACLE
!| VAR      |<->| TELEMAC VARIABLES ASSOCIATED TO AN OBSTACLE
!| HPROP    |-->| RELEVANT WATER DEPTH AT THIS STAGE OF THE CALL
!| DT       |-->| TIME STEP IN SECONDS
!| NPOIN    |-->| NUMBER OF NODES IN THE 2D MESH
!| ENTET    |-->| WHETHER OR NOT TO PARTICIPATE IN THE PRINTOUT LISTING
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(OBJ_OBSTACLE), INTENT(INOUT) :: GEO
      TYPE(OBJ_VARIABLES), INTENT(INOUT) :: VAR
      INTEGER, INTENT(IN) :: NPOIN
      LOGICAL, INTENT(IN) :: ENTET
      DOUBLE PRECISION, INTENT(IN)  :: DT
      DOUBLE PRECISION, INTENT(IN)  :: HPROP(NPOIN)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!-----------------------------------------------------------------------
!
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE SET_BRC_APERTURE
!
!=======================================================================
!
      END MODULE OBS_BREACH
