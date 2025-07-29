!                         ***************
                          MODULE OBS_WEIR
!                         ***************
!
!***********************************************************************
! BIEF   V9P1
!***********************************************************************
!
!brief    Module containing all subroutines to deal with
!+        the specifics of obstacles (OBS_) of types weirs (WEI),
!+        defined as masked areas through which fluxes are
!+        computed or controlled.
!
!history  S.E. BOURBAN (EDF R&D)
!+        01/02/2021
!+        V9P1
!+        Initial implementation.
!+        This work is inspired from work done at HRW by M.S. TURNBULL
!+        together with S.E. BOURBAN
!
!history  S.E. BOURBAN (EDF R&D) M.S. TURNBULL (HRW)
!+        26/04/2023
!+        V9P1
!+        Correction to GET_WEI_FLOWRATE to work on a shared dataset
!+        across all processors.
!+        Repatriation of specific hydraulics' laws within their
!+        own obstable's type, here GET_WEI_HYDRAULICS placed first
!+        after CONTAINS                            .
!
!history  S.E. BOURBAN (EDF R&D)
!+        13/07/2024
!+        V9P1
!+        Correction to GET_WEI_TRACRATE to work with mates.
!
!history  S.E.BOURBAN (EDF R&D)
!+        13/07/2024
!+        V9P1
!+        Allowing for pond-to-pond connectivity
!
!history  S.E. BOURBAN (EDF R&D)
!+        13/07/2024
!+        V9P1
!+        Extending the use of obstacles from 2D to 3D.
!
!history  S.E. BOURBAN (EDF R&D), S. SMOLDERS (Flanders Hydraulics)
!+        21/08/2024
!+        V9P1
!+        Wave-spotting to mimic mesh resolution-dependent thickness
!
!history  S.E. BOURBAN (EDF R&D), M.S. TURNBULL (HRW)
!+        20/06/2025
!+        V9P1
!+        Correction to the balance of tracers in 2D/3D and FE/FV.
!
!details
!+       One polyline can be used by multiple obstacle definitions
!+         for instance if weirs of different crests are placed
!+         within the same barrier.
!+       Only one polyline can be used to mask an aera.
!+       The upstream and downstream sides of a polyline depend on
!+         the orientation of the polyline - upstream is on the right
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
!     STRUCTURE OBJ_WEIR
!
      TYPE OBJ_WEIR
!
        INTEGER OLAW,DLAW
        DOUBLE PRECISION YS,HP, ALPHA,THETA,GAMMA
        CHARACTER(LEN=32) NPOND(2)
!
        INTEGER :: NWORD = 14
        CHARACTER(LEN=32) :: KWORD(14) = (/
     &    'TYPE OF HYDRAULIC LAW           ' ,    !  1: OLAW
     &    'OPEN WIDTH                      ' ,    !  2: GEO%WIDTH
     &    'CREST ELEVATION                 ' ,    !  3: YS
     &    'LAW OF DISCHARGE COEFFICIENT    ' ,    !  4: DLAW
     &    'DISCHARGE COEFFICIENT           ' ,    !  5: ALPHA
     &    'HEIGHT OF THE WEIR CREST        ' ,    !  6: HP
     &    'ANGLE OF V-SHAPED WEIR OPENING  ' ,    !  7: THETA
     &    'ANGLE OF TILTATION              ' ,    !  8: GAMMA
     &    'TIME RELAXATION FACTOR          ' ,    !  9: GEO%ALAX
     &    'NUMBER OF RELAXATION STEPS      ' ,    ! 10: GEO%NLAX
     &    'DISTANCE OF INFLUENCE           ' ,    ! 11: GEO%EINF
     &    'MAXIMUM NUMBER OF CONNECTIVITY  ' ,    ! 12: GEO%NWAVES
     &    'NAME OF THE PAIRED STORAGE POND ' ,    ! 13: NPOND(2)
     &    'TYPE OF IMPLEMENTATION          ' /)   ! 14: GEO%OMSK
!
        TYPE(OBJ_OBSTACLE) :: GEO
        TYPE(OBJ_VARIABLES) :: VAR
!
      END TYPE OBJ_WEIR
!
!=======================================================================
!
!     SAVED ARRAY OF WEIRS (OBJ_WEIR)
!
      INTEGER :: N_WEIRS = 0
      TYPE(OBJ_WEIR), ALLOCATABLE, DIMENSION(:) :: OBS_WEI
!
!=======================================================================
!
      CONTAINS
!
!=======================================================================
!
!                        ***************************
        DOUBLE PRECISION FUNCTION GET_WEI_HYDRAULICS
!                        ***************************
     &( AT,LT,GRAV,J,YP,SL1,SL2,LD1,LD2 )
!
!***********************************************************************
! BIEF   V9P1
!***********************************************************************
!
!brief    Hydraulics' laws applicable to weirs.
!
!history  S.E. BOURBAN (EDF R&D)
!+        01/02/2021
!+        V9P1
!+        Initial implementation.
!+        This work is inspired from work done at HRW by M.S. TURNBULL
!+        together with S.E. BOURBAN
!
!details
!+       Hydraulics' laws applicable to weirs. These obstables are
!+       coded so to be reversible, depending on the level upstream
!+       and downstream of the obstacle.
!+       Weirs are defined by:
!+       - TYPE OF HYDRAULIC LAW and
!+       - LAW OF DISCHARGE COEFFICIENT
!
!reference
!+        DISCHARGE LAW FOR A SUBMERGED WEIR
!+        ANCIENNEMENT SUBROUTINE LOINOY AUTHORED BY
!+        V. GUINOT (LHF) in 1996
!
!reference
!+        DISCHARGE LAW FOR A UNSUBMERGED WEIR
!+        ANCIENNEMENT SUBROUTINE LOIDEN AUTHORED BY
!+        V. GUINOT (LHF) in 1996
!
!reference
!+        DISCHARGE LAW FOR AN INCLINATED WEIR
!+        ANCIENNEMENT SUBROUTINE LOIDEN AUTHORED BY
!+        C. COULET (ARTELIA), 2013 BASED ON THE CARIMA CODE
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| AT            |-->| CURRENT TIME IN SECOND
!| LT            |-->| CURRENT TIME ITERATION (FROM 0 AT THE START)
!| GRAV          |-->| GRAVITY
!| J             |-->| OBSTACLE J
!| YP            |-->| VARIABLE HEIGHT OF THE PAIR
!| SL1,SL2       |-->| WATER LEVEL ON EITHER SIDE OF THE OBSTACLE
!| LD1,LD2       |-->| DYNAMIC LOAD ON EITHER SIDE OF THE OBSTACLE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: LT,J
      DOUBLE PRECISION, INTENT(IN) :: AT,GRAV,YP,SL1,SL2,LD1,LD2
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER OLAW,DLAW
      DOUBLE PRECISION YS,ALPHA,LENGTH,HP,THETA,GAMMA,C,Q,SLUP,SLDW,
     &  LDUP,CD,PI
!
!-----------------------------------------------------------------------
!
      OLAW = OBS_WEI(J)%OLAW
      DLAW = OBS_WEI(J)%DLAW
      YS = OBS_WEI(J)%YS + YP
      HP = OBS_WEI(J)%HP
      LENGTH = OBS_WEI(J)%GEO%EPAI
      ALPHA = OBS_WEI(J)%ALPHA
      THETA = OBS_WEI(J)%THETA
      GAMMA = OBS_WEI(J)%GAMMA
!     _________________________________________________________________
!     CHECK ON THE DIRECTION OF THE FLOW
!
      IF(SL1.GE.SL2) THEN
!       SL1 IS UPSTREAM
        SLUP = SL1-YS
        SLDW = SL2-YS
        LDUP = LD1
!        LDDW = LD2
        C = 1.D0
      ELSE
        SLUP = SL2-YS
        SLDW = SL1-YS
        LDUP = LD2
!        LDDW = LD1
        C = -1.D0
      ENDIF
!
!     DEFAULT
      Q = 0.D0
!
      IF(SLUP.GT.0.D0) THEN
!     _________________________________________________________________
!     DISCHARGE LAWS FOR WEIR
!
        SELECT CASE(OLAW)
!
!       CLASSIC RECTANGULAR WEIRS ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
          CASE(1:3)   ! SHARP-, BROAD- AND TILT-CRESTED WEIR
!
!           ~~> SHARP-CRESTED WEIR COEFFICIENT
!
            IF(DLAW.EQ.1) THEN             ! -> ROUSSE, 1950: CD ~ 0.6
              SLUP = SLUP + LDUP
              CD = ALPHA
!
            ELSEIF(DLAW.EQ.2) THEN         ! -> BAZIN, 1
              IF(HP.LT.SLUP) GOTO 501
              CD = (0.6075D0 + 0.00273375D0 / SLUP)
     &             * (1.D0 + 0.55D0*(1.D0 - YS/(SLUP+YS))**2)
!
            ELSEIF(DLAW.EQ.3) THEN         ! -> BAZIN, 2
              IF(HP.LT.SLUP) GOTO 501
              SLUP = SLUP + LDUP
              CD = 0.627D0 + 0.018D0 * SLUP / HP
!
            ELSEIF(DLAW.EQ.4) THEN         ! -> REHBOCK,
              IF(HP.LT.SLUP) GOTO 501
              SLUP = SLUP + 0.0011D0
              CD = 0.60345D0 + 0.0813D0 * SLUP / HP
!
            ELSEIF(DLAW.EQ.5) THEN         ! -> SWISS SIA
              IF(HP.LT.SLUP) GOTO 501
              CD = 0.615*(1.D0 + 1.D0 /(1000D0*SLUP + 1.6D0))
     &             * (1.D0 + 0.5D0*(1.D0 - YS/(SLUP+YS))**2)
!
            ENDIF
!
!           ~~> BROAD-CRESTED WEIR CORRECTION -
            IF(OLAW.EQ.2 .AND. LENGTH.GT.SQRT(3.D0)) THEN
              CD = CD * LENGTH / SQRT(3.D0)
!
!           ~~> TILTED WEIR CORRECTION
            ELSEIF(OLAW.EQ.3) THEN
              CD = CD * (1.D0 - 0.3902D0*(THETA/180.D0))
!
            ENDIF
!           UNSUBMERGED WEIR
            CD = CD * 2.D0 * SQRT(2.D0*GRAV) / 3.D0
            Q =  CD * SLUP**1.5D0
!
!           SUBMERGED WEIR CORRECTION
            IF(SLDW.GE.0.D0) THEN
              Q = Q * (1.D0 - (SLDW/SLUP)**1.5D0)**0.385D0
            ENDIF
!
!       CLASSIC V-SHAPED WEIRS ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
          CASE(4)
            PI = 4.D0 * ATAN(1.D0)
!
            IF(DLAW.EQ.1) THEN
              SLUP = SLUP + LDUP
              CD = ALPHA
!
            ELSEIF(DLAW.EQ.2) THEN         ! -> HEYNDRICKX,
              CD = (0.5775D0 + 0.214D0/SLUP**1.25D0)
     &             *(1.D0+0.25D0/(TAN(GAMMA*PI/360.D0)*(SLUP+HP)**2))
!
            ELSEIF(DLAW.EQ.3) THEN         ! -> CONE,
              CD = (0.5746875D0 + 0.0058125D0/TAN(GAMMA*PI/360.D0))
     &        * (3.28D0*SLUP)
     &        **(-0.0195D0/(0.75D0*TAN(GAMMA*PI/360.D0)))
!
            ELSEIF(DLAW.EQ.4) THEN         ! -> HAGER,
!              CD = (1.D0 + 0.66D0/(TAN(GAMMA*PI/360.D0)*SLUP**1.5D0))
!     &        * (1.D0 + (TAN(GAMMA*PI/360.D0)*SLUP**2 /
!     &           (3.D0*WIDTH*(SLUP+HP)))**2) / SQRT(3.D0)
!
!            ELSEIF(DLAW.EQ.5) THEN         ! ->
!              CD = 0.607165052D0 - 0.000874466963D0*THETA + 6.10393334D-6*THETA**2
!     k (ft.) = 0.0144902648D0 - 0.00033955535D0 THETA
!              + 3.29819003D0-6 THETA**2
!              - 1.06215442D0-8 THETA**3
!
            ENDIF
!
!           UNSUBMERGED WEIR
            CD = CD*8.D0*SQRT(2.D0*GRAV)*TAN(THETA*PI/360.D0)/15.D0
            Q =  CD*SLUP**2.5D0
!
!           SUBMERGED WEIR
!            IF(SLDW.GE.0.D0) THEN
!              Q = Q * (1.D0-(SLDW/SLUP)**1.5D0)**0.385D0
!            ENDIF
!
!       CLASSIC TRAPEZOIDAL WEIRS ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!          CASE(4)
!
!
!       LAW UNKNOWN ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!        CASE DEFAULT
        END SELECT
      ENDIF
!
      GET_WEI_HYDRAULICS = C*Q
      RETURN
!
 501  CONTINUE
      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE GET_WEI_HYDRAULICS'
      WRITE(LU,*) '    HEIGHT OF THE WEIR CREST IS TOO SMALL FOR'
      WRITE(LU,*) '    LAW OF DICHARGE COEFFICIENT: ',DLAW
      CALL PLANTE(1)
      STOP
!
!-----------------------------------------------------------------------
!
      RETURN
      END FUNCTION GET_WEI_HYDRAULICS
!
!=======================================================================
!
!                     ********************************
                      SUBROUTINE READ_FIC_WEI_SETTINGS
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
      OBS_WEI(J)%OLAW = 1
      OBS_WEI(J)%GEO%WIDTH = -1.D0  ! USE THE COMPUTED WIDTH IF < 0
      OBS_WEI(J)%YS = 0.D0
      OBS_WEI(J)%DLAW = 1
      OBS_WEI(J)%ALPHA = 0.6D0      ! WILL BE MULTIPLY BY 2/3 `/2g
      OBS_WEI(J)%HP = 1.D0          ! IN CASE OLAW.EQ.3
      OBS_WEI(J)%THETA = 45.D0      ! V-SHAPED OPEN ANGLE
      OBS_WEI(J)%GAMMA = 0.D0       ! TILTATION ANGLE FROM VERTICAL
      OBS_WEI(J)%GEO%ALAX = 0.5D0
      OBS_WEI(J)%GEO%NLAX = 5
      OBS_WEI(J)%GEO%EINF = OBS_WEI(J)%GEO%EPAI
      OBS_WEI(J)%GEO%NWAVES = 0
      OBS_WEI(J)%NPOND = ''
      OBS_WEI(J)%GEO%PONDID = 0
      OBS_WEI(J)%GEO%OMSK = 1       ! 1:MASK // 5:HYDRO
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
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
      DO I=1,OBS_WEI(J)%NWORD
        K5 = VERIFY(OBS_WEI(J)%KWORD(I), ' ', BACK=.TRUE.)
        IF(OBS_WEI(J)%KWORD(I)(1:K5).EQ.STRING(K1:K2)) THEN
          K = I
        ENDIF
      ENDDO
!     _________________________________________________________________
!     SET THE VALUE OF THAT KEYWORD
!
      IF(K.EQ.1) THEN
        READ(STRING(K3:K4),*) OBS_WEI(J)%OLAW
      ELSEIF(K.EQ.2) THEN
        READ(STRING(K3:K4),*) OBS_WEI(J)%GEO%WIDTH
      ELSEIF(K.EQ.3) THEN
        READ(STRING(K3:K4),*) OBS_WEI(J)%YS
      ELSEIF(K.EQ.4) THEN
        READ(STRING(K3:K4),*) OBS_WEI(J)%DLAW
      ELSEIF(K.EQ.5) THEN
        READ(STRING(K3:K4),*) OBS_WEI(J)%ALPHA
      ELSEIF(K.EQ.6) THEN
        READ(STRING(K3:K4),*) OBS_WEI(J)%HP
      ELSEIF(K.EQ.7) THEN
        READ(STRING(K3:K4),*) OBS_WEI(J)%THETA
      ELSEIF(K.EQ.8) THEN
        READ(STRING(K3:K4),*) OBS_WEI(J)%GAMMA
      ELSEIF(K.EQ.9) THEN
        READ(STRING(K3:K4),*) OBS_WEI(J)%GEO%ALAX
      ELSEIF(K.EQ.10) THEN
        READ(STRING(K3:K4),*) OBS_WEI(J)%GEO%NLAX
      ELSEIF(K.EQ.11) THEN
        READ(STRING(K3:K4),*) OBS_WEI(J)%GEO%EINF
      ELSEIF(K.EQ.12) THEN
        READ(STRING(K3:K4),*) OBS_WEI(J)%GEO%NWAVES
      ELSEIF(K.EQ.13) THEN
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
          OBS_WEI(J)%NPOND(1)(1:) = TRIM(STRING(K3:K4))
          OBS_WEI(J)%GEO%PONDID = -1
        ELSE
!         BOTH ARE PONDS
          OBS_WEI(J)%NPOND(1)(1:) = TRIM(STRING(K3:K1-1))
          OBS_WEI(J)%NPOND(2)(1:) = TRIM(STRING(K1:K4))
          OBS_WEI(J)%GEO%PONDID = -2
        ENDIF
      ELSEIF(K.EQ.14) THEN
        READ(STRING(K3:K4),*) OBS_WEI(J)%GEO%OMSK
      ELSE
        GOTO 201
      ENDIF
!
      GOTO 100
!
 101  CONTINUE
      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_WEI_SETTINGS'
      WRITE(LU,*) '    THE WEIR DEFINITION IS EXPECTING SINGLE'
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
                        SUBROUTINE GET_WEI_FLOWRATE
!                       ***************************
!
     &( GEO,VAR,SMH,FU,FV,SUMQ,GRAV,AT,LT,DT,NPOIN,ENTET )
!
!***********************************************************************
! BIEF   V9P1
!***********************************************************************
!
!brief    Set the 1D flow transfer through all PAIRs, calling on
!+        GET_WEI_HYDRAULICS multiple times.
!
!history  S.E. BOURBAN (EDF R&D)
!+        01/02/2021
!+        V9P1
!+        Initial implementation.
!
!history  S.E. BOURBAN (EDF R&D), S. SMOLDERS (Flanders Hydraulics)
!+        21/08/2024
!+        V9P1
!+        Correction to allow tracers to combine at the same places.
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
      INTEGER JPAIR,NT,K
      INTEGER JPOIN,KPOIN,WAVE,PU,PD,IPU,IPD
      LOGICAL COMPUTE
      DOUBLE PRECISION HU,HD,UU,UD,VU,VD,UVU,UVD,ZU,ZD
      DOUBLE PRECISION QIJ,YP,QT
!
!-----------------------------------------------------------------------
!
      NT = GEO%NPOIN
      QT = 0.D0
!
      DO JPAIR=1,GEO%NPAIRS
        WAVE = GEO%PAIRS(JPAIR)%WAVE
        IF(WAVE.NE.1) CYCLE
!
!       ~~~> UPSTREAM AND DOWNSTREAM LEVELS AND DYNAMIC LOADS
        PU = GEO%PAIRS(JPAIR)%PU
        IF(PU.EQ.0) THEN
          HU = OBS_PND(GEO%PONDID(1))%WLVL
          ZU = 0.D0
          UU = 0.D0
          VU = 0.D0
        ELSE
          HU = S_SMOOTH(PU,VAR%H,NT,GEO)+S_SMOOTH(PU,VAR%Z(1,1),NT,GEO)
          ZU = VAR%Z(PU,1)
          UU = S_SMOOTH(PU,VAR%U,NT,GEO)
          VU = S_SMOOTH(PU,VAR%V,NT,GEO)
        ENDIF
!
        PD = GEO%PAIRS(JPAIR)%PD
        IF(PD.EQ.0) THEN
          HD = OBS_PND(GEO%PONDID(2))%WLVL
          ZD = 0.D0
          UD = 0.D0
          VD = 0.D0
        ELSE
          HD = S_SMOOTH(PD,VAR%H,NT,GEO)+S_SMOOTH(PD,VAR%Z(1,1),NT,GEO)
          ZD = VAR%Z(PD,1)
          UD = S_SMOOTH(PD,VAR%U,NT,GEO)
          VD = S_SMOOTH(PD,VAR%V,NT,GEO)
        ENDIF
!
        UVU = (UU**2+VU**2)/(2.D0*GRAV)
        UVD = (UD**2+VD**2)/(2.D0*GRAV)
!
        YP = GEO%PAIRS(JPAIR)%DATUM
!     _________________________________________________________________
!
!       ~~~> HARSH CHECKING FOR CONSISTENCY OF LEVELS
        COMPUTE = .TRUE.
        IF(HU.GE.HD) THEN
          COMPUTE = COMPUTE.AND.ZU.LT.(OBS_WEI(GEO%OBJ)%YS+YP)
        ENDIF
        IF(HD.GE.HU) THEN
          COMPUTE = COMPUTE.AND.ZD.LT.(OBS_WEI(GEO%OBJ)%YS+YP)
        ENDIF
!     _________________________________________________________________
!
!       ~~~> TARGET DISCHARGE
        IF(COMPUTE) THEN
          QIJ = GET_WEI_HYDRAULICS(AT,LT,GRAV,GEO%OBJ,YP,HU,HD,UVU,UVD)
        ELSE
          QIJ = 0.D0
        ENDIF
        QIJ = QIJ * GEO%PAIRS(JPAIR)%WIDTH
        QIJ = T_SMOOTH(QIJ,JPAIR,'   ',GEO)
        IF(ABS(QIJ).LT.1.D-13) CYCLE
!
!     _________________________________________________________________
!
!       ~~~> APPLY CHANGES TO THE CONTINUITY SOURCE TERMS
        IF(PU.EQ.0) THEN
          OBS_PND(GEO%PONDID(1))%SUMV =
     &      OBS_PND(GEO%PONDID(1))%SUMV - QIJ*DT
        ELSE
          IPU = 0
          DO K=1,GEO%NMATES
            IF(GEO%MATES(K)%PM.EQ.PU) IPU = K
          ENDDO
          IF(IPU.NE.0) THEN
            DO K=1,GEO%MATES(IPU)%DIMS
              KPOIN = GEO%MATES(IPU)%S(K)
              IF(GEO%IPID(KPOIN).EQ.IPID) THEN
                JPOIN = GEO%IPOIN(KPOIN)
                SMH(JPOIN) = SMH(JPOIN) - QIJ/GEO%MATES(IPU)%W(K)
                SUMQ(JPOIN) = SUMQ(JPOIN) - QIJ
     &            * GEO%SURFAC(KPOIN)/GEO%MATES(IPU)%W(K)
              ENDIF
              GEO%MATES(IPU)%Q(K) = - QIJ
     &          * GEO%SURFAC(KPOIN)/GEO%MATES(IPU)%SUMA
            ENDDO
          ENDIF
        ENDIF
        IF(PD.EQ.0) THEN
          OBS_PND(GEO%PONDID(2))%SUMV =
     &      OBS_PND(GEO%PONDID(2))%SUMV + QIJ*DT
        ELSE
          IPD = 0
          DO K=1,GEO%NMATES
            IF(GEO%MATES(K)%PM.EQ.PD) IPD = K
          ENDDO
          IF(IPD.NE.0) THEN
            DO K=1,GEO%MATES(IPD)%DIMS
              KPOIN = GEO%MATES(IPD)%S(K)
              IF(GEO%IPID(KPOIN).EQ.IPID) THEN
                JPOIN = GEO%IPOIN(KPOIN)
                SMH(JPOIN) = SMH(JPOIN) + QIJ/GEO%MATES(IPD)%W(K)
                SUMQ(JPOIN) = SUMQ(JPOIN) - QIJ
     &            * GEO%SURFAC(KPOIN)/GEO%MATES(IPD)%W(K)
              ENDIF
              GEO%MATES(IPD)%Q(K) = - QIJ
     &          * GEO%SURFAC(KPOIN)/GEO%MATES(IPD)%SUMA
            ENDDO
          ENDIF
        ENDIF
!
!       ~~~> APPLY CHANGES TO THE MOMENTUM SOURCE TERMS
!
!       ~~~> SUMS UP FOR WRITE UP
!
        IF(ENTET) THEN
          QT = QT + QIJ ! NO ABS HERE = NET FLUX
        ENDIF
!
      ENDDO ! JPAIR = 1,NPAIRS
!
      IF(ENTET) THEN
        WRITE(LU,4020) GEO%NAME(1:8),QT
      ENDIF
4020  FORMAT(10X,'DISCHAGE THROUGH ',A12,': ', G16.7 ,' M3/S')
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_WEI_FLOWRATE
!
!=======================================================================
!
!                       ***************************
                        SUBROUTINE GET_WEI_TRACRATE
!                       ***************************
!
     &( GEO,VAR,TSCEXP,DT,SUMQ,NPOIN,ENTET )
!
!***********************************************************************
! BIEF   V9P1
!***********************************************************************
!
!brief    Set the 1D tracer transfer through all PAIRs, given a
!+        computed flow by GET_WEI_FLOWRATE.
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V9P1
!+        Initial implementation.
!
!history  S.E. BOURBAN (EDF R&D), S. SMOLDERS (Flanders Hydraulics)
!+        21/08/2024
!+        V9P1
!+        Correction to allow tracers to combine at the same places.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| GEO      |<->| GEOMETRY ASSOCIATED TO AN OBSTACLE
!| VAR      |<->| TELEMAC VARIABLES ASSOCIATED TO AN OBSTACLE
!| TSCEXP   |<->| SOURCE TERM FOR THE TRACER CONSERVATION EQUATION
!| DT       |-->| TIME STEP IN SECONDS
!| SUMQ     |-->| SUM OF ALL DISCHANRGES INTO ONE NODE, FOR EACH NODE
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
      INTEGER JPOIN,KPOIN,WAVE,JPAIR,ITRAC,IPLAN
      INTEGER IA,IB,PU,PD,K,IPU,IPD,IMATE
      DOUBLE PRECISION QIJ,TIJ,TIK
!
!-----------------------------------------------------------------------
!
!     _________________________________________________________________
!
!     ~~~> ACTIVATE SOURCES OF TRACERS
      DO ITRAC=1,VAR%NTRAC
        TSCEXP%ADR(ITRAC)%P%TYPR='Q'
      ENDDO
!
!     _________________________________________________________________
!
!     ~~~> LOOP ON EVERY PAIRS
      DO JPAIR=1,GEO%NPAIRS
        WAVE = GEO%PAIRS(JPAIR)%WAVE
        IF(WAVE.NE.1) CYCLE
!
!       ~~~> RECORDED FLOW THROUGH THE PAIR
        QIJ = GEO%RELAX(JPAIR,1)%VLAX(1)
        IF(ABS(QIJ).LT.1.D-13) CYCLE
!
!       ~~~> NODE NUMBERS ON THE LOCAL MESH DEPENDING ON THE FLUX
        IF(QIJ.GE.0.D0) THEN
          IA = 1
          PU = GEO%PAIRS(JPAIR)%PU
          IB = 2
          PD = GEO%PAIRS(JPAIR)%PD
        ELSE
          IA = 2
          PU = GEO%PAIRS(JPAIR)%PD
          IB = 1
          PD = GEO%PAIRS(JPAIR)%PU
        ENDIF
        IPU = 0
        IPD = 0
        IF((PU+PD).GT.0) THEN
          DO K=1,GEO%NMATES
            IF(GEO%MATES(K)%PM.EQ.PU) IPU = K
            IF(GEO%MATES(K)%PM.EQ.PD) IPD = K
          ENDDO
        ENDIF
!
!     _________________________________________________________________
!
!       ~~~> APPLY CHANGES TO THE DOWNSTREAM MASS CONSERVATION TERMS
        IF(PU.EQ.0 .AND. PD.EQ.0) THEN
!         > DOWNSTREAM AND UPSTREAM ARE PONDS
          DO ITRAC=1,VAR%NTRAC
            OBS_PND(GEO%PONDID(IB))%SUMT(ITRAC) =
     &        OBS_PND(GEO%PONDID(IB))%SUMT(ITRAC) +
     &        OBS_PND(GEO%PONDID(IA))%T(ITRAC)*ABS(QIJ)*DT
          ENDDO
        ELSEIF(PD.EQ.0) THEN
!       > DOWNSTREAM IS A POND AND UPSTREAM IS NOT
          IPU = 0
          DO K=1,GEO%NMATES
            IF(GEO%MATES(K)%PM.EQ.PU) IPU = K
          ENDDO
          IF( IPU.NE.0 ) THEN
            DO ITRAC=1,VAR%NTRAC
              TIJ = 0.D0
              DO JPOIN=1,GEO%MATES(IPU)%DIMS
                IMATE = GEO%MATES(IPU)%S(JPOIN)
                IF(VAR%NPLAN.EQ.1 .OR. VAR%H(IMATE).LT.1.D-13) THEN
                  TIK = VAR%T(ITRAC,IMATE,1)
                ELSE
                  TIK = 0.D0
                  DO IPLAN = 1,VAR%NPLAN-1
                    TIK = TIK +
     &      ( VAR%T(ITRAC,IMATE,IPLAN+1) + VAR%T(ITRAC,IMATE,IPLAN) )*
     &      ( VAR%Z(IMATE,IPLAN+1) - VAR%Z(IMATE,IPLAN) )
                  ENDDO
                  TIK = 0.5D0 * TIK / MAX(1.D-13,
     &              (VAR%Z(IMATE,VAR%NPLAN)-VAR%Z(IMATE,1)))
                ENDIF
                TIJ = TIJ + TIK * ABS(GEO%MATES(IPU)%Q(JPOIN))
                IF( MOD(VAR%C(ITRAC),7).EQ.0 ) THEN
!               > FV MASSES UPSTREAM IN 2D ONLY
                  IF(GEO%IPID(IMATE).EQ.IPID) THEN
                    KPOIN = GEO%IPOIN(IMATE)
                    TSCEXP%ADR(ITRAC)%P%R(KPOIN) =
     &                TSCEXP%ADR(ITRAC)%P%R(KPOIN)
     &                - TIK * ABS(GEO%MATES(IPU)%Q(JPOIN))
                  ENDIF
                ENDIF
              ENDDO
              OBS_PND(GEO%PONDID(IB))%SUMT(ITRAC) =
     &          OBS_PND(GEO%PONDID(IB))%SUMT(ITRAC) + TIJ * DT
            ENDDO
          ENDIF
        ELSEIF(PU.EQ.0) THEN
!       > DOWNSTREAM IS NOT POND BUT UPSTREAM IS
          IPD = 0
          DO K=1,GEO%NMATES
            IF(GEO%MATES(K)%PM.EQ.PD) IPD = K
          ENDDO
          IF( IPD.NE.0 ) THEN
            DO ITRAC=1,VAR%NTRAC
              TSCEXP%ADR(ITRAC)%P%TYPR='Q'
              TIJ = OBS_PND(GEO%PONDID(IA))%T(ITRAC)
!             > APPLIES THE CONCENTRATION COMING OUT OF THE PAIR
              DO JPOIN=1,GEO%MATES(IPD)%DIMS
                IMATE = GEO%MATES(IPD)%S(JPOIN)
                IF(GEO%IPID(IMATE).EQ.IPID) THEN
                  TIK = TIJ
                  IF(VAR%NPLAN.EQ.1) THEN
                    IF( MOD(VAR%C(ITRAC),3).EQ.0 )
     &                TIK = TIJ - VAR%T(ITRAC,IMATE,1)
                    IF( MOD(VAR%C(ITRAC),7).EQ.0 )
     &                TIK = TIJ * ABS(GEO%MATES(IPD)%Q(JPOIN))
                    KPOIN = GEO%IPOIN(IMATE)
                    TSCEXP%ADR(ITRAC)%P%R(KPOIN) =
     &                TSCEXP%ADR(ITRAC)%P%R(KPOIN) + TIK
                  ELSE
                    DO IPLAN=1,VAR%NPLAN
                      KPOIN = GEO%IPOIN(IMATE) + (IPLAN-1)*VAR%MPOIN
                      TSCEXP%ADR(ITRAC)%P%R(KPOIN) =
     &                  TSCEXP%ADR(ITRAC)%P%R(KPOIN) +
     &                  ( TIK-VAR%T(ITRAC,IMATE,IPLAN) )
!>     &                   /( VAR%M(IMATE) + SUMQ(KPOIN)*DT )
!     &                  (TIJ-VAR%T(ITRAC,IMATE,IPLAN)) *
!     &                  ABS(QIJ) / VAR%M(IMATE) *
!!     &                  (TIJ-VAR%T(ITRAC,IMATE,IPLAN)) * ABS(QIJ)
!!     &                  / (VAR%M(IMATE) + GEO%SOURCQ(IMATE)*DT) *
!     &                  GEO%SURFAC(IMATE)/GEO%MATES(IPD)%SUMA
                    ENDDO
                  ENDIF
                ENDIF
              ENDDO
            ENDDO
          ENDIF
        ELSE
!         > NEITHER DOWNSTREAM NOR UPSTREAM ARE PONDS
          IPU = 0
          IPD = 0
          DO K=1,GEO%NMATES
            IF(GEO%MATES(K)%PM.EQ.PU) IPU = K
            IF(GEO%MATES(K)%PM.EQ.PD) IPD = K
          ENDDO
          IF( IPU*IPD.NE.0 ) THEN
            DO ITRAC=1,VAR%NTRAC
!             > COMPUTES THE CONCENTRATION ENTERING THE PAIR
              TSCEXP%ADR(ITRAC)%P%TYPR='Q'
              TIJ = 0.D0
              DO JPOIN=1,GEO%MATES(IPU)%DIMS
                IMATE = GEO%MATES(IPU)%S(JPOIN)
                IF(VAR%NPLAN.EQ.1 .OR. VAR%H(IMATE).LT.1.D-13) THEN
                  TIK = VAR%T(ITRAC,IMATE,1)
                ELSE
                  TIK = 0.D0
                  DO IPLAN=1,VAR%NPLAN-1
                    TIK = TIK +
     &      ( VAR%T(ITRAC,IMATE,IPLAN+1) + VAR%T(ITRAC,IMATE,IPLAN) )*
     &      ( VAR%Z(IMATE,IPLAN+1) - VAR%Z(IMATE,IPLAN) )
                  ENDDO
                  TIK = 0.5D0 * TIK / MAX(1.D-13,
     &              (VAR%Z(IMATE,VAR%NPLAN)-VAR%Z(IMATE,1)))
                ENDIF
                TIJ = TIJ + TIK * ABS(GEO%MATES(IPU)%Q(JPOIN))
                IF( MOD(VAR%C(ITRAC),7).EQ.0 ) THEN
!               > FV MASSES UPSTREAM IN 2D ONLY
                  IF(GEO%IPID(IMATE).EQ.IPID) THEN
                    KPOIN = GEO%IPOIN(IMATE)
                    TSCEXP%ADR(ITRAC)%P%R(KPOIN) =
     &                TSCEXP%ADR(ITRAC)%P%R(KPOIN)
     &                - TIK * ABS(GEO%MATES(IPU)%Q(JPOIN))
                  ENDIF
                ENDIF
              ENDDO
              TIK = TIJ
!             > APPLIES THE CONCENTRATION COMING OUT OF THE PAIR
              DO JPOIN=1,GEO%MATES(IPD)%DIMS
                IMATE = GEO%MATES(IPD)%S(JPOIN)
                IF(GEO%IPID(IMATE).EQ.IPID) THEN
                  IF(VAR%NPLAN.EQ.1) THEN
                    IF( MOD(VAR%C(ITRAC),7).NE.0 ) TIK = TIJ/ABS(QIJ)
                    IF( MOD(VAR%C(ITRAC),3).EQ.0 )
     &                TIK = TIJ/ABS(QIJ) - VAR%T(ITRAC,IMATE,1)
                    KPOIN = GEO%IPOIN(IMATE)
                    TSCEXP%ADR(ITRAC)%P%R(KPOIN) =
     &                TSCEXP%ADR(ITRAC)%P%R(KPOIN) + TIK
                  ELSE
                    TIK = TIJ/ABS(QIJ)
                    DO IPLAN=1,VAR%NPLAN
                      KPOIN = GEO%IPOIN(IMATE) + (IPLAN-1)*VAR%MPOIN
                      TSCEXP%ADR(ITRAC)%P%R(KPOIN) =
     &                  TSCEXP%ADR(ITRAC)%P%R(KPOIN) +
     &                  ( TIK-VAR%T(ITRAC,IMATE,IPLAN) )
!>     &                   /( VAR%M(IMATE) + SUMQ(KPOIN)*DT )
!     &                  (TIJ-VAR%T(ITRAC,IMATE,IPLAN)) *
!     &                  ABS(QIJ) / VAR%M(IMATE) *
!!     &                  (TIJ-VAR%T(ITRAC,IMATE,IPLAN)) * ABS(QIJ)
!!     &                  / (VAR%M(IMATE) + GEO%SOURCQ(IMATE)*DT) *
!     &                  GEO%SURFAC(IMATE)/GEO%MATES(IPD)%SUMA
                    ENDDO
                  ENDIF
                ENDIF
              ENDDO
            ENDDO
          ELSE
      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE GET_WEI_TRACRATE'
      WRITE(LU,*) '    ONE OF THE PAIRED NODE DOES NOT SEEM TO BE'
      WRITE(LU,*) '    ASSOCIATED WITH ANY MATES, NOT EVEN ITSELF'
            CALL PLANTE(1)
            STOP
          ENDIF
        ENDIF
!     _________________________________________________________________
!
!     ~~~> APPLY CHANGES TO THE UPSTREAM MASS CONSERVATION TERMS
!
        IF(PU.EQ.0) THEN
          DO ITRAC=1,VAR%NTRAC
            OBS_PND(GEO%PONDID(IA))%SUMT(ITRAC) =
     &        OBS_PND(GEO%PONDID(IA))%SUMT(ITRAC) -
     &        OBS_PND(GEO%PONDID(IA))%T(ITRAC)*ABS(QIJ)*DT
          ENDDO
        ENDIF
!     _________________________________________________________________
!
      ENDDO ! JPAIR = 1,GEO%NPAIRS
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_WEI_TRACRATE
!
!=======================================================================
!
!                       ***************************
                        SUBROUTINE SET_WEI_APERTURE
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
!+        V9P4
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| GEO      |<->| GEOMETRY ASSOCIATED TO AN OBSTACLE
!| VAR      |<->| TELEMAC VARIABLES ASSOCIATED TO AN OBSTACLE
!| DT       |-->| TIME STEP IN SECONDS
!| HPROP    |-->| RELEVANT WATER DEPTH AT THIS STAGE OF THE CALL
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
      END SUBROUTINE SET_WEI_APERTURE
!
!=======================================================================
!
      END MODULE OBS_WEIR
