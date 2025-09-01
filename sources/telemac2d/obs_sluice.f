!> @brief Module containing all subroutines to deal with obstacles
!!        defined as masked or porous areas through which fluxes
!!        are computed or controlled.
!!
!! @details
!! One polyline can be used by multiple obstacle definitions
!! for instance if weirs of different crests are placed
!! within the same barrier.
!!
!! Only one polyline can be used to mask an aera.
!! The upstream and downstream sides of a polyline depend on
!! the orientation of the polyline - upstream is on the right
      MODULE OBS_SLUICE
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
      TYPE OBJ_SLUICE
!
        INTEGER OLAW,NOBS
        DOUBLE PRECISION A1SLUICE, A0SLUICE, CWSLUICE
        DOUBLE PRECISION ALPHAEBB, ALPHAFLOOD
        CHARACTER(LEN=32) NPOND(2)
!
        INTEGER :: NWORD = 11
        CHARACTER(LEN=32) :: KWORD(11) = (/
     &    'TYPE OF HYDRAULIC LAW           ' ,    !  1: OLAW
     &    'NUMBER OF SLUICES WITHIN        ' ,    !  2: NOBS
     &    'SLUICE THROAT AREA              ' ,    !  3: A1SLUICE
     &    'SLUICE EXIT AREA                ' ,    !  4: A0SLUICE
     &    'WIDTH OF CAISSON                ' ,    !  5: CWSLUICE
     &    'DISCHARGE COEFFICIENT ON EBB    ' ,    !  6: ALPHAEBB
     &    'DISCHARGE COEFFICIENT ON FLOOD  ' ,    !  7: ALPHAFLOOD
     &    'TIME RELAXATION FACTOR          ' ,    !  8: GEO%ALAX
     &    'NUMBER OF RELAXATION STEPS      ' ,    !  9: GEO%NLAX
     &    'DISTANCE OF INFLUENCE           ' ,    ! 10: GEO%EINF
     &    'NAME OF THE PAIRED STORAGE POND ' /)   ! 11: NPOND(2)
!
        TYPE(OBJ_OBSTACLE) :: GEO
        TYPE(OBJ_VARIABLES) :: VAR
!
      END TYPE OBJ_SLUICE
!
!=======================================================================
!
!       2) COMMON VARIABLES
!
!     NOTE:
!
!-----------------------------------------------------------------------
!
      INTEGER :: N_SLUICES = 0
      TYPE(OBJ_SLUICE), ALLOCATABLE, DIMENSION(:) :: OBS_SLU
!
!=======================================================================
!
      CONTAINS
!
!=======================================================================
!
!> @brief Hydraulics' laws applicable to sluice gates.
!!
!! @param[in]     AT   CURRENT TIME IN SECOND
!! @param[in]     LT   CURRENT TIME ITERATION (FROM 0 AT THE START)
!! @param[in]     GRAV GRAVITY
!! @param[in]     J    OBSTACLE J
!! @param[in]     SL1  WATER LEVEL ON A SIDE OF THE OBSTACLE
!! @param[in]     SL2  WATER LEVEL ON THE OTHER SIDE OF THE OBSTACLE
!! @param[in]     LD1  DYNAMIC LOAD ON A SIDE OF THE OBSTACLE
!! @param[in]     LD2  DYNAMIC LOAD ON THE OTHER SIDE OF THE OBSTACLE
      DOUBLE PRECISION FUNCTION GET_SLU_HYDRAULICS
     &( AT,LT,GRAV,J,SL1,SL2,LD1,LD2 )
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
!-----------------------------------------------------------------------
!
!     _________________________________________________________________
!
!
!-----------------------------------------------------------------------
!
      RETURN
      END FUNCTION GET_SLU_HYDRAULICS
!
!=======================================================================
!
!> @brief Set a default value for all parameters defining the obstacle
!!        (see DICO in the module declaration above).
!!        Then reads and sets these with the values read from the user
!!        file : FILE OF SETTINGS FOR THE OBSTACLES
!!
!! @param[in]     IFIC UNIT DEFINING FILE OF SETTINGS FOR THE OBSTACLES
!! @param[in]     J    ID NUMBER OF THE OBSTACLE
      SUBROUTINE READ_FIC_SLU_SETTINGS
     &( IFIC,J )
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
      OBS_SLU(J)%OLAW = 1
      OBS_SLU(J)%NOBS = 1
      OBS_SLU(J)%A1SLUICE = 0.D0
      OBS_SLU(J)%A0SLUICE = 0.D0
      OBS_SLU(J)%CWSLUICE = 0.D0
      OBS_SLU(J)%ALPHAEBB = 0.D0
      OBS_SLU(J)%ALPHAFLOOD = 0.D0
      OBS_SLU(J)%GEO%ALAX = 0.95D0
      OBS_SLU(J)%GEO%NLAX = 4
      OBS_SLU(J)%GEO%EINF =  OBS_SLU(J)%GEO%EPAI
      OBS_SLU(J)%NPOND = ''
      OBS_SLU(J)%GEO%PONDID = 0
!      OBS_SLU(J)%VAR%NTRAC = MAX( 1,NTRAC )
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
      DO I=1,OBS_SLU(J)%NWORD
        K5 = VERIFY(OBS_SLU(J)%KWORD(I), ' ', BACK=.TRUE.)
        IF(OBS_SLU(J)%KWORD(I)(1:K5).EQ.STRING(K1:K2)) THEN
          K = I
        ENDIF
      ENDDO
!     _________________________________________________________________
!     SET THE VALUE OF THAT KEYWORD
!
      IF(K.EQ.1) THEN
        READ(STRING(K3:K4),*) OBS_SLU(J)%OLAW
      ELSEIF(K.EQ.2) THEN
        READ(STRING(K3:K4),*) OBS_SLU(J)%NOBS
      ELSEIF(K.EQ.3) THEN
        READ(STRING(K3:K4),*) OBS_SLU(J)%A1SLUICE
      ELSEIF(K.EQ.4) THEN
        READ(STRING(K3:K4),*) OBS_SLU(J)%A0SLUICE
      ELSEIF(K.EQ.5) THEN
        READ(STRING(K3:K4),*) OBS_SLU(J)%CWSLUICE
      ELSEIF(K.EQ.6) THEN
        READ(STRING(K3:K4),*) OBS_SLU(J)%ALPHAEBB
      ELSEIF(K.EQ.7) THEN
        READ(STRING(K3:K4),*) OBS_SLU(J)%ALPHAFLOOD
      ELSEIF(K.EQ.8) THEN
        READ(STRING(K3:K4),*) OBS_SLU(J)%GEO%ALAX
      ELSEIF(K.EQ.9) THEN
        READ(STRING(K3:K4),*) OBS_SLU(J)%GEO%NLAX
      ELSEIF(K.EQ.10) THEN
        READ(STRING(K3:K4),*) OBS_SLU(J)%GEO%EINF
      ELSEIF(K.EQ.11) THEN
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
          OBS_SLU(J)%NPOND(1)(1:) = TRIM(STRING(K3:K4))
          OBS_SLU(J)%GEO%PONDID = -1
        ELSE
!         BOTH ARE PONDS
          OBS_SLU(J)%NPOND(1)(1:) = TRIM(STRING(K3:K1-1))
          OBS_SLU(J)%NPOND(2)(1:) = TRIM(STRING(K1:K4))
          OBS_SLU(J)%GEO%PONDID = -2
        ENDIF
      ELSE
        GOTO 201
      ENDIF
!
      GOTO 100
!
 101  CONTINUE
      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_CVT_SETTINGS'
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
!> @brief Set the 1D flow transfer through all PAIRs, calling on
!!        GET_SLU_HYDRAULICS multiple times.
!!
!! @param[in,out] GEO   GEOMETRY ASSOCIATED TO AN OBSTACLE
!! @param[in,out] VAR   TELEMAC VARIABLES ASSOCIATED TO AN OBSTACLE
!! @param[in,out] SMH   SOURCE TERM FOR THE CONTINUITY EQUATION
!! @param[in,out] FU    SOURCE TERM FOR THE U-MOMENTUM EQUATION
!! @param[in,out] FV    SOURCE TERM FOR THE V-MOMENTUM EQUATION
!! @param[in,out] SUMQ  SUM OF ALL SOURCE/SINK TERMS WITHIN EACH MESH NODE
!! @param[in]     GRAV  GRAVITATIONAL CONSTANT
!! @param[in]     AT    CURRENT TIME IN SECONDS
!! @param[in]     LT    CURRENT TIME ITERATION (FROM 0 AT THE START)
!! @param[in]     DT    TIME STEP IN SECONDS
!! @param[in]     NPOIN NUMBER OF NODES IN THE 2D MESH
!! @param[in]     ENTET WHETHER OR NOT TO PARTICIPATE IN THE PRINTOUT LISTING
      SUBROUTINE GET_SLU_FLOWRATE
     &( GEO,VAR,SMH,FU,FV,SUMQ,GRAV,AT,LT,DT,NPOIN,ENTET )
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
      END SUBROUTINE GET_SLU_FLOWRATE
!
!=======================================================================
!
!> @brief Set the 1D tracer transfer through all PAIRs, given a
!!        computed flow by GET_SLU_FLOWRATE.
!!
!! @param[in,out] GEO    GEOMETRY ASSOCIATED TO AN OBSTACLE
!! @param[in,out] VAR    TELEMAC VARIABLES ASSOCIATED TO AN OBSTACLE
!! @param[in,out] TSCEXP SOURCE TERM FOR THE TRACER CONSERVATION EQUATION
!! @param[in]     DT     TIME STEP IN SECONDS
!! @param[in]     SUMQ   SUM OF ALL SOURCE/SINK TERMS WITHIN EACH MESH NODE
!! @param[in]     NPOIN  NUMBER OF NODES IN THE 2D MESH
!! @param[in]     ENTET  WHETHER OR NOT TO PARTICIPATE IN THE PRINTOUT LISTING
      SUBROUTINE GET_SLU_TRACRATE
     &( GEO,VAR,TSCEXP,DT,SUMQ,NPOIN,ENTET )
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
      END SUBROUTINE GET_SLU_TRACRATE
!
!=======================================================================
!
      END MODULE OBS_SLUICE
