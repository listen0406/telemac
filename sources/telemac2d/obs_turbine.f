!                         ******************
                          MODULE OBS_TURBINE
!                         ******************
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
      TYPE OBJ_TURBINE
!
        INTEGER OLAW,DLAW
        DOUBLE PRECISION YS,YP,YD,YT, ALPHA,THETA,GAMMA
        CHARACTER(LEN=32) NPOND(2)
!
        LOGICAL AREACURVE
!
        INTEGER :: NWORD = 6
        CHARACTER(LEN=32) :: KWORD(6) = (/
     &    'TYPE OF HYDRAULIC LAW           ' ,    !  1: OLAW
     &    'NUMBER OF TURBINES WITHIN       ' ,    !  2: NOBS
     &    'TIME RELAXATION FACTOR          ' ,    !  3: GEO%ALAX
     &    'NUMBER OF RELAXATION STEPS      ' ,    !  4: GEO%NLAX
     &    'DISTANCE OF INFLUENCE           ' ,    !  5: GEO%EINF
     &    'NAME OF THE PAIRED STORAGE POND ' /)   !  6: NPOND(2)
!
        TYPE(OBJ_OBSTACLE) :: GEO
        TYPE(OBJ_VARIABLES) :: VAR
!
      END TYPE OBJ_TURBINE
!
!=======================================================================
!
!       2) COMMON VARIABLES
!
!     NOTE:
!
!-----------------------------------------------------------------------
!
      INTEGER :: N_TURBINES = 0
      TYPE(OBJ_TURBINE), ALLOCATABLE, DIMENSION(:) :: OBS_TBI
!
!=======================================================================
!
      CONTAINS
!
!=======================================================================
!
!                        ***************************
        DOUBLE PRECISION FUNCTION GET_TBI_HYDRAULICS
!                        ***************************
     &( AT,LT,GRAV,J,SL1,SL2,LD1,LD2 )
!
!***********************************************************************
! BIEF   V9P1
!***********************************************************************
!
!brief    Hydraulics' laws applicable to turbines.
!
!history  S.E. BOURBAN (EDF R&D)
!+        20/06/2023
!+        V9P1
!+        Initial implementation. Empirical formulations to be added.
!
!reference
!+        DISCHARGE LAW FOR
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
      INTEGER OLAW
      DOUBLE PRECISION YS,YD,YT,ALPHA,LENGTH,C,Q,SLUP,SLDW,LDUP,LDDW
!
!-----------------------------------------------------------------------
!
      OLAW = OBS_TBI(J)%OLAW
      YS = OBS_TBI(J)%YS
      YD = OBS_TBI(J)%YD
      YT = OBS_TBI(J)%YT
      LENGTH = OBS_TBI(J)%GEO%EPAI
      ALPHA = OBS_TBI(J)%ALPHA
!     _________________________________________________________________
!     CHECK ON THE DIRECTION OF THE FLOW
!
      IF(SL1.GE.SL2) THEN
!       SL1 IS UPSTREAM
        SLUP = SL1-YS
        SLDW = SL2-YS
        LDUP = LD1
        LDDW = LD2
        C = 1.D0
      ELSE
        SLUP = SL2-YS
        SLDW = SL1-YS
        LDUP = LD2
        LDDW = LD1
        C = -1.D0
      ENDIF
!
!     DEFAULT
      Q = 0.D0
!
      IF(SLUP.GT.0.D0) THEN
!     _________________________________________________________________
!     DISCHARGE LAWS FOR BRIDGE
!
        SELECT CASE(OLAW)
!
!       CLASSIC BRIDGE ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
          CASE(1)
!
!     ~~>   BRIDGE WORKS LIKE A WEIR
            IF(SLUP.LT.YD) THEN
!              Q = GET_WEI_HYDRAULICS( AT,LT,GRAV,1,      ! OLAW=1
!     &                    SL1,SL2,LD1,LD2,YS,ALPHA,LENGTH )
!
!     ~~>   BRIDGE WORKS AS A PRESSURED ORIFICE
            ELSEIF(SLUP.LT.YT) THEN

!     ~~>   ... BOTH A PRESSURED ORIFICE AND A BROAD CRESTED WEIR
            ELSE
!              Q = Q + GET_WEI_HYDRAULICS( AT,LT,GRAV,2,  ! OLAW=2
!     &                    SL1,SL2,LD1,LD2,YS,ALPHA,LENGTH )

            ENDIF
!
!       "INCLINATED" WEIR ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
          CASE(2)
            Q = 0.D0
!
!
!       LAW UNKNOWN ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!        CASE DEFAULT
        END SELECT
      ENDIF
!
      GET_TBI_HYDRAULICS = C*Q
!
!-----------------------------------------------------------------------
!
      RETURN
      END FUNCTION GET_TBI_HYDRAULICS
!
!=======================================================================
!
!                     ********************************
                      SUBROUTINE READ_FIC_TBI_SETTINGS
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
      OBS_TBI(J)%OLAW = 1
      OBS_TBI(J)%GEO%WIDTH = -1.D0  ! USE THE COMPUTED WIDTH IF < 0
      OBS_TBI(J)%YS = 0.D0
      OBS_TBI(J)%YD = HUGE(1.D0)
      OBS_TBI(J)%YT = 2.D0 * OBS_TBI(J)%YD
      OBS_TBI(J)%ALPHA = 0.4D0
      OBS_TBI(J)%GEO%ALAX = 0.95D0
      OBS_TBI(J)%GEO%NLAX = 4
      OBS_TBI(J)%GEO%EINF = OBS_TBI(J)%GEO%EPAI
      OBS_TBI(J)%NPOND = ''
      OBS_TBI(J)%GEO%PONDID = 0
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
      DO I=1,OBS_TBI(J)%NWORD
        K5 = VERIFY(OBS_TBI(J)%KWORD(I), ' ', BACK=.TRUE.)
        IF(OBS_TBI(J)%KWORD(I)(1:K5).EQ.STRING(K1:K2)) THEN
          K = I
        ENDIF
      ENDDO
!     _________________________________________________________________
!     SET THE VALUE OF THAT KEYWORD
!
      IF(K.EQ.1) THEN
        READ(STRING(K3:K4),*) OBS_TBI(J)%OLAW
      ELSEIF(K.EQ.2) THEN
        READ(STRING(K3:K4),*) OBS_TBI(J)%GEO%WIDTH
      ELSEIF(K.EQ.3) THEN
        READ(STRING(K3:K4),*) OBS_TBI(J)%YS
      ELSEIF(K.EQ.4) THEN
        READ(STRING(K3:K4),*) OBS_TBI(J)%YD
      ELSEIF(K.EQ.5) THEN
        READ(STRING(K3:K4),*) OBS_TBI(J)%YT
      ELSEIF(K.EQ.6) THEN
        READ(STRING(K3:K4),*) OBS_TBI(J)%ALPHA
      ELSEIF(K.EQ.7) THEN
        READ(STRING(K3:K4),*) OBS_TBI(J)%GEO%ALAX
      ELSEIF(K.EQ.8) THEN
        READ(STRING(K3:K4),*) OBS_TBI(J)%GEO%NLAX
      ELSEIF(K.EQ.9) THEN
        READ(STRING(K3:K4),*) OBS_TBI(J)%GEO%EINF
      ELSEIF(K.EQ.10) THEN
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
          OBS_TBI(J)%NPOND(1)(1:) = TRIM(STRING(K3:K4))
          OBS_TBI(J)%GEO%PONDID = -1
        ELSE
!         BOTH ARE PONDS
          OBS_TBI(J)%NPOND(1)(1:) = TRIM(STRING(K3:K1-1))
          OBS_TBI(J)%NPOND(2)(1:) = TRIM(STRING(K1:K4))
          OBS_TBI(J)%GEO%PONDID = -2
        ENDIF
      ELSE
        GOTO 201
      ENDIF
!
      GOTO 100
!
 101  CONTINUE
      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_TBI_SETTINGS'
      WRITE(LU,*) '    THE SLUICE DEFINITION IS EXPECTING SINGLE'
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
!                     ***************************
                      SUBROUTINE GET_TBI_FLOWSRCE
!                     ***************************
!
     &( GEO,VAR,SMH,FU,FV,SUMQ,GRAV,AT,LT,DT,NPOIN,ENTET )
!
!***********************************************************************
! BIEF   V9P1
!***********************************************************************
!
!brief    Set the 1D flow transfer through all PAIRs, calling on
!+        GET_TBI_HYDRAULICS multiple times.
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
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_TBI_FLOWSRCE
!
!=======================================================================
!
!                       ***************************
                        SUBROUTINE GET_TBI_TRACSRCE
!                       ***************************
!
     &( GEO,VAR,TSCEXP,DT,SUMQ,NPOIN,ENTET )
!
!***********************************************************************
! BIEF   V9P1
!***********************************************************************
!
!brief    Set the 1D tracer transfer through all PAIRs, given a
!+        computed flow by GET_TBI_FLOWSRCE.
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
      END SUBROUTINE GET_TBI_TRACSRCE
!
!=======================================================================
!
      END MODULE OBS_TURBINE
