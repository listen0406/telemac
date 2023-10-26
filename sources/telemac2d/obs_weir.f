!                         ***************
                          MODULE OBS_WEIR
!                         ***************
!
!**********************************************************************
! BIEF   V8P5
!**********************************************************************
!
!brief    Module containing all subroutines to deal with
!+        the specifics of obstacles (OBS_) of types weirs (WEI),
!+        defined as masked areas through which fluxes are
!+        computed or controlled.
!
!history  S.E. BOURBAN (EDF R&D)
!+        01/02/2021
!+        V8P3
!+        Initial implementation.
!+        This work is inspired from work done at HRW by M.S. TURNBULL
!+        together with S.E. BOURBAN
!
!history  S.E. BOURBAN (EDF R&D) M.S. TURNBULL (HRW)
!+        26/04/2023
!+        V8P5
!+        Correction to GET_WEI_FLOWRATE to work on a shared dataset
!+        acrosss all processors.
!+        Repatriation of specific hydraulics' laws within their
!+        own obstable's type, here GET_WEI_HYDRAULICS placed first
!+        after CONTAINS                            .
!
!details
!+       One polyline can be used by multiple obstacle definitions
!+         for instance if weirs of different crests are placed
!+         within the same barrier.
!+       Only one polyline can be used to mask an aera.
!+       The upstream and downstream sides of a polyline depends on
!+         the orientation of the polyline - upstream is on the right
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF, ONLY : IPID, BIEF_OBJ
      USE OBS_GEOMETRY, ONLY :
     &  OBJ_OBSTACLE, OBJ_VARIABLES, S_SMOOTH, T_SMOOTH
!
      IMPLICIT NONE
!
!======================================================================
!
!     STRUCTURE OBJ_WEIR
!      > KWORD and parameters, GEO and VAR
!
      TYPE OBJ_WEIR
!
        INTEGER OLAW,DLAW
        DOUBLE PRECISION YS,YP, ALPHA,THETA,GAMMA
        CHARACTER(LEN=32) NPOND
!
        INTEGER :: NWORD = 12
        CHARACTER(LEN=32) :: KWORD(12) = (/
     &    'TYPE OF HYDRAULIC LAW           ' ,    !  1: OLAW
     &    'OPEN WIDTH                      ' ,    !  2: GEO%WIDTH
     &    'CREST ELEVATION                 ' ,    !  3: YS
     &    'LAW OF DISCHARGE COEFFICIENT    ' ,    !  4: DLAW
     &    'DISCHARGE COEFFICIENT           ' ,    !  5: ALPHA
     &    'HEIGHT OF THE WEIR CREST        ' ,    !  6: YP
     &    'ANGLE OF V-SHAPED WEIR OPENING  ' ,    !  7: THETA
     &    'ANGLE OF TILTATION              ' ,    !  8: GAMMA
     &    'TIME RELAXATION FACTOR          ' ,    !  9: GEO%ALAX
     &    'NUMBER OF RELAXATION STEPS      ' ,    ! 10: GEO%NLAX
     &    'DISTANCE OF INFLUENCE           ' ,    ! 11: GEO%EINF
     &    'NAME OF THE PAIRED STORAGE POND ' /)   ! 12: NPOND
!
        TYPE(OBJ_OBSTACLE) :: GEO
        TYPE(OBJ_VARIABLES) :: VAR
!
      END TYPE OBJ_WEIR
!
!======================================================================
!
!     SAVED ARRAY OF WEIRS (OBJ_WEIR)
!
      INTEGER N_WEIRS
      TYPE(OBJ_WEIR), ALLOCATABLE, DIMENSION(:) :: OBS_WEI
!
!======================================================================
!
      CONTAINS
!
!======================================================================
!
!                        ***************************
        DOUBLE PRECISION FUNCTION GET_WEI_HYDRAULICS
!                        ***************************
     &( AT,LT,GRAV,J,SL1,SL2,LD1,LD2 )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief    Hydraulics' laws applicable to weirs.
!
!history  S.E. BOURBAN (EDF R&D)
!+        01/02/2021
!+        V8P3
!+        Initial implementation.
!+        This work is inspired from work done at HRW by M.S. TURNBULL
!+        together with S.E. BOURBAN
!
!details
!+       Hydraulics' laws applicable to weirs. These obstables are
!+       coded so to be reversible, depending on the level upstream
!+       and downstream of the obstacle.
!+       Weirs are defined by :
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
!| LT            |-->| CURRENT TIME ITERATION (FROM 0 AT THE START)
!| AT            |-->| CURRENT TIME IN SECOND
!| J             |-->| OBSTACLE J
!| GRAV          |-->| GRAVITY
!| SL1,SL2       |-->| WATER LEVEL ON EITHER SIDE OF THE OBSTACLE
!| LD1,LD2       |-->| DYNAMIC LOAD ON EITHER SIDE OF THE OBSTACLE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
      INTEGER, INTENT(IN) :: LT, J
      DOUBLE PRECISION, INTENT(IN) :: AT,GRAV, SL1,SL2,LD1,LD2
!
      INTEGER OLAW,DLAW
      DOUBLE PRECISION YS,ALPHA,LENGTH,YP,THETA,GAMMA,
     &  C,Q,SLUP,SLDW,LDUP,LDDW,CD,PI
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      OLAW = OBS_WEI(J)%OLAW
      DLAW = OBS_WEI(J)%DLAW
      YS = OBS_WEI(J)%YS
      YP = OBS_WEI(J)%YP
      LENGTH = OBS_WEI(J)%GEO%EPAI
      ALPHA = OBS_WEI(J)%ALPHA
      THETA = OBS_WEI(J)%THETA
      GAMMA = OBS_WEI(J)%GAMMA
!     _________________________________________________________________
!     CHECK ON THE DIRECTION OF THE FLOW
!
      IF( SL1.GE.SL2 ) THEN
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
      IF( SLUP.GT.0.D0 ) THEN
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
            IF( DLAW.EQ.1 ) THEN             ! -> ROUSSE, 1950: CD ~ 0.6
              SLUP = SLUP + LDUP
              CD = ALPHA
!
            ELSEIF( DLAW.EQ.2 ) THEN         ! -> BAZIN, 1
              IF( YP.LT.SLUP ) GOTO 501
              CD = ( 0.6075 + 0.00273375 / SLUP )
     &             * ( 1.D0 + 0.55*( 1.D0 - YS/(SLUP+YS) )**2 )
!
            ELSEIF( DLAW.EQ.3 ) THEN         ! -> BAZIN, 2
              IF( YP.LT.SLUP ) GOTO 501
              SLUP = SLUP + LDUP
              CD = 0.627 + 0.018 * SLUP / YP
!
            ELSEIF( DLAW.EQ.4 ) THEN         ! -> REHBOCK,
              IF( YP.LT.SLUP ) GOTO 501
              SLUP = SLUP + 0.0011
              CD = 0.60345 + 0.0813 * SLUP / YP
!
            ELSEIF( DLAW.EQ.5 ) THEN         ! -> SWISS SIA
              IF( YP.LT.SLUP ) GOTO 501
              CD = 0.615*( 1.D0 + 1.D0 /( 1000*SLUP + 1.6 ) )
     &             * ( 1.D0 + 0.5*( 1.D0 - YS/(SLUP+YS) )**2 )
!
            ENDIF
!
!           ~~> BROAD-CRESTED WEIR CORRECTION -
            IF( OLAW.EQ.2 .AND. LENGTH.GT.SQRT(3.D0) ) THEN
              CD = CD * LENGTH / SQRT( 3.D0 )
!
!           ~~> TILTED WEIR CORRECTION
            ELSEIF( OLAW.EQ.3 ) THEN
              CD = CD * ( 1.D0 - 0.3902*( THETA/180.D0 ) )
!
            ENDIF
!           UNSUBMERGED WEIR
            CD = CD * 2.D0 * SQRT( 2.D0*GRAV ) / 3.D0
            Q =  CD * ( SLUP )**1.5D0
!
!           SUBMERGED WEIR CORRECTION
            IF( SLDW.GE.0.D0 ) THEN
              Q = Q * ( 1.D0 - (SLDW/SLUP)**1.5D0 )**0.385
            ENDIF
!
!       CLASSIC V-SHAPED WEIRS ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
          CASE(4)
            PI = 4.D0 * ATAN( 1.D0 )
!
            IF( DLAW.EQ.1 ) THEN
              SLUP = SLUP + LDUP
              CD = ALPHA
!
            ELSEIF( DLAW.EQ.2 ) THEN         ! -> HEYNDRICKX,
              CD = ( 0.5775 + 0.214/SLUP**1.25 )
     &             * ( 1.D0 + 0.25D0 /
     &                ( TAN(GAMMA*PI/360.D0) * (SLUP+YP)**2 ) )
!
            ELSEIF( DLAW.EQ.3 ) THEN         ! -> CONE,
              CD = ( 0.5746875 + 0.0058125/TAN(GAMMA*PI/360.D0) )
     &        * ( 3.28*SLUP )**( -0.0195/(0.75*TAN(GAMMA*PI/360.D0)) )
!
            ELSEIF( DLAW.EQ.4 ) THEN         ! -> HAGER,
!              CD = ( 1.D0 + 0.66/( TAN(GAMMA*PI/360.D0)*SLUP**1.5 ) )
!     &        * ( 1.D0 + ( TAN(GAMMA*PI/360.D0)*SLUP**2 /
!     &           ( 3.D0*WIDTH*(SLUP+YP) ) )**2 ) / SQRT(3.D0)
!
!            ELSEIF( DLAW.EQ.5 ) THEN         ! ->
!              CD = 0.607165052 - 0.000874466963*THETA + 6.10393334D-6*THETA**2
!     k (ft.) = 0.0144902648 - 0.00033955535 THETA
!              + 3.29819003x10-6 THETA**2
!              - 1.06215442x10-8 THETA**3
!
            ENDIF
!
!           UNSUBMERGED WEIR
            CD = CD * 8.D0 * SQRT( 2.D0*GRAV )
     &        * TAN(THETA*PI/360.D0) / 15.D0
            Q =  CD * ( SLUP )**2.5D0
!
!           SUBMERGED WEIR
!            IF( SLDW.GE.0.D0 ) THEN
!              Q = Q * ( 1.D0 - (SLDW/SLUP)**1.5D0 )**0.385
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
!----------------------------------------------------------------------
!
      RETURN
      END FUNCTION GET_WEI_HYDRAULICS
!
!======================================================================
!
!                    ********************************
                     SUBROUTINE READ_FIC_WEI_SETTINGS
!                    ********************************
!
     &( IFIC,J,IERR,NTRAC )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief    Set a default value for all parameters defining the obstacle
!+        (see DICO in the module declaration above).
!+        Then reads and set these with the values read from the user
!+        file : FILE OF SETTINGS FOR THE OBSTACLES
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
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
      INTEGER, INTENT(IN) ::  IFIC, J, NTRAC
      INTEGER, INTENT(INOUT) :: IERR
      INTEGER I, K, K0, K1, K2, K3, K4, K5
!
      CHARACTER*2500 STRING
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!     _________________________________________________________________
!     SET DEFAULT VALUES
!
      OBS_WEI(J)%OLAW = 1
      OBS_WEI(J)%GEO%WIDTH = -1.D0  ! USE THE COMPUTED WIDTH IF < 0
      OBS_WEI(J)%YS = 0.D0
      OBS_WEI(J)%DLAW = 1
      OBS_WEI(J)%ALPHA = 0.6D0      ! WILL BE MULTIPLY BY 2/3 `/2g
      OBS_WEI(J)%YP = 1.D0          ! IN CASE OLAW.EQ.3
      OBS_WEI(J)%THETA = 45.D0      ! V-SHAPED OPEN ANGLE
      OBS_WEI(J)%GAMMA = 0.D0       ! TILTATION ANGLE FROM VERTICAL
      OBS_WEI(J)%GEO%ALAX = 0.95D0
      OBS_WEI(J)%GEO%NLAX = 4
      OBS_WEI(J)%GEO%EINF = OBS_WEI(J)%GEO%EPAI
      OBS_WEI(J)%NPOND = ''
      OBS_WEI(J)%GEO%ISPOND = .FALSE.
      OBS_WEI(J)%VAR%DEJA = .FALSE.
      OBS_WEI(J)%VAR%NTRAC = MAX( 1,NTRAC )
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
!     _________________________________________________________________
!     FIND THE ASSOCIATED KEYWORD
!
      K = 0
      DO I = 1,OBS_WEI(J)%NWORD
        K5 = VERIFY(OBS_WEI(J)%KWORD(I), ' ', BACK=.TRUE.)
        IF (OBS_WEI(J)%KWORD(I)(1:K5).EQ.STRING(K1:K2) ) THEN
          K = I
        ENDIF
      END DO
!     _________________________________________________________________
!     SET THE VALUE OF THAT KEYWORD
!
      IF( K.EQ.1 ) THEN
        READ(STRING(K3:K4),*) OBS_WEI(J)%OLAW
      ELSEIF( K.EQ.2 ) THEN
        READ(STRING(K3:K4),*) OBS_WEI(J)%GEO%WIDTH
      ELSEIF( K.EQ.3 ) THEN
        READ(STRING(K3:K4),*) OBS_WEI(J)%YS
      ELSEIF( K.EQ.4 ) THEN
        READ(STRING(K3:K4),*) OBS_WEI(J)%DLAW
      ELSEIF( K.EQ.5 ) THEN
        READ(STRING(K3:K4),*) OBS_WEI(J)%ALPHA
      ELSEIF( K.EQ.6 ) THEN
        READ(STRING(K3:K4),*) OBS_WEI(J)%YP
      ELSEIF( K.EQ.7 ) THEN
        READ(STRING(K3:K4),*) OBS_WEI(J)%THETA
      ELSEIF( K.EQ.8 ) THEN
        READ(STRING(K3:K4),*) OBS_WEI(J)%GAMMA
      ELSEIF( K.EQ.9 ) THEN
        READ(STRING(K3:K4),*) OBS_WEI(J)%GEO%ALAX
      ELSEIF( K.EQ.10 ) THEN
        READ(STRING(K3:K4),*) OBS_WEI(J)%GEO%NLAX
      ELSEIF( K.EQ.11 ) THEN
        READ(STRING(K3:K4),*) OBS_WEI(J)%GEO%EINF
      ELSEIF( K.EQ.12 ) THEN
        OBS_WEI(J)%NPOND(1:) = STRING(K3:K4)
        OBS_WEI(J)%GEO%ISPOND = .TRUE.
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
!                       ***************************
                        SUBROUTINE GET_WEI_FLOWRATE
!                       ***************************
!
     &( GEO,VAR,SMH,FU,FV,GRAV,AT,LT,DT,NPOIN,ENTET )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief    Set the flow 1D transfer through all PAIRs, calling on
!+        GET_WEI_HYDRAULICS multiple times.
!
!history  S.E. BOURBAN (EDF R&D)
!+        01/02/2021
!+        V8P3
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| O             |<->| AN OBSTACLE' GEOMETRY, FOR ANY OBSTACLE
!| LT            |-->| CURRENT TIME ITERATION (FROM 0 AT THE START)
!| AT            |-->| CURRENT TIME IN SECOND
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
      TYPE(OBJ_OBSTACLE), INTENT(INOUT) :: GEO
      TYPE(OBJ_VARIABLES), INTENT(INOUT) :: VAR
      INTEGER, INTENT(IN) :: NPOIN,LT
      LOGICAL, INTENT(IN) :: ENTET
      DOUBLE PRECISION, INTENT(IN) :: AT,DT, GRAV
      DOUBLE PRECISION, INTENT(INOUT) :: FU(NPOIN),FV(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: SMH(NPOIN)
!
      INTEGER JPAIR,NT
      INTEGER JPOIN,KPOIN,WAVE, PU,PD, N1LAX,N2LAX
      DOUBLE PRECISION HU,HD,UU,UD,VU,VD,UVU,UVD, QIJ,WIDTH,SUMQ
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      NT = GEO%NPOIN
      N1LAX = GEO%N1LAX
      N2LAX = GEO%N2LAX
      SUMQ = 0.D0
!
      DO JPAIR = 1,GEO%NPAIRS
        WAVE = GEO%PAIRS(JPAIR)%WAVE
        IF( WAVE.NE.1 ) CYCLE
!
!       ~~~> UPSTREAM AND DOWNSTREAM LEVELS AND DYNAMIC LOADS
        PU = GEO%PAIRS(JPAIR)%PU
        IF( PU.EQ.0 ) THEN
          HU = S_SMOOTH( 0,VAR%H,NT,GEO )
     &         + S_SMOOTH( 0,VAR%ZF,NT,GEO )
          UU = 0.D0
          VU = 0.D0
        ELSE
          HU = S_SMOOTH( PU,VAR%H,NT,GEO )
     &         + S_SMOOTH( PU,VAR%ZF,NT,GEO )
          UU = S_SMOOTH( PU,VAR%U,NT,GEO )
          VU = S_SMOOTH( PU,VAR%V,NT,GEO )
        ENDIF
!
        PD = GEO%PAIRS(JPAIR)%PD
        IF( PD.EQ.0 ) THEN
          HD = S_SMOOTH( 0,VAR%H,NT,GEO )
     &           + S_SMOOTH( 0,VAR%ZF,NT,GEO )
          UD = 0.D0
          VD = 0.D0
        ELSE
          HD = S_SMOOTH( PD,VAR%H,NT,GEO )
     &           + S_SMOOTH( PD,VAR%ZF,NT,GEO )
          UD = S_SMOOTH( PD,VAR%U,NT,GEO )
          VD = S_SMOOTH( PD,VAR%V,NT,GEO )
        ENDIF
!
        UVU = ( UU**2+VU**2 )/( 2.D0*GRAV )
        UVD = ( UD**2+VD**2 )/( 2.D0*GRAV )
!
        WIDTH = GEO%PAIRS(JPAIR)%WIDTH
!
!       ~~~> TARGET DISCHARGE
        QIJ = GET_WEI_HYDRAULICS( AT,LT,GRAV,GEO%OBJ,HU,HD,UVU,UVD )
        QIJ = T_SMOOTH( QIJ,JPAIR,'   ',GEO )
!
!       ~~~> APPLY CHANGES TO THE CONTINUITY SOURCE TERMS
        IF( PU.EQ.0 ) THEN
          GEO%POND%SUMV = GEO%POND%SUMV - QIJ*WIDTH*DT
        ELSE
          JPOIN = GEO%IPOIN(PU)
          IF( GEO%IPID(PU).EQ.IPID ) THEN
            SMH(JPOIN) = SMH(JPOIN) - QIJ*WIDTH / GEO%SURFAC(PU)
          ENDIF
        ENDIF
        IF( PD.EQ.0 ) THEN
          GEO%POND%SUMV = GEO%POND%SUMV + QIJ*WIDTH*DT
        ELSE
          KPOIN = GEO%IPOIN(PD)
          IF( GEO%IPID(PD).EQ.IPID ) THEN
            SMH(KPOIN) = SMH(KPOIN) + QIJ*WIDTH / GEO%SURFAC(PD)
          ENDIF
        ENDIF
!
!       ~~~> APPLY CHANGES TO THE MOMENTUM SOURCE TERMS
!
!       ~~~> SUMS UP FOR WRITE UP
!
        IF( ENTET ) THEN
          SUMQ = SUMQ + QIJ*WIDTH ! NO ABS HERE = NET FLUX
        ENDIF
!
      ENDDO ! JPAIR = 1,NPAIRS
!
      IF( ENTET ) THEN
        WRITE(LU,4020) GEO%NAME(1:8),SUMQ
      ENDIF
4020  FORMAT(10X,'DISCHAGE THROUGH ',A12,': ', G16.7 ,' M3/S')
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_WEI_FLOWRATE
!
!======================================================================
!
!                       ***************************
                        SUBROUTINE GET_WEI_TRACRATE
!                       ***************************
!
     &( GEO,VAR,TSCEXP,DT,HPROP,NPOIN,ENTET )
!
!**********************************************************************
! BIEF   V8P4
!**********************************************************************
!
!brief
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V8P3
!+        FIRST IMPLEMENTATION
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| O             |<->| AN OBSTACLE' GEOMETRY, FOR ANY OBSTACLE
!| LT            |-->| CURRENT TIME ITERATION (FROM 0 AT THE START)
!| AT            |-->| CURRENT TIME IN SECOND
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
      TYPE(OBJ_OBSTACLE), INTENT(INOUT) :: GEO
      TYPE(OBJ_VARIABLES), INTENT(INOUT) :: VAR
      INTEGER, INTENT(IN) :: NPOIN
      LOGICAL, INTENT(IN) :: ENTET
      DOUBLE PRECISION, INTENT(IN)  :: DT
      DOUBLE PRECISION, INTENT(IN)  :: HPROP(NPOIN)
      TYPE(BIEF_OBJ), INTENT(INOUT) :: TSCEXP
!
      INTEGER JPAIR,ITRAC
      INTEGER JPOIN,KPOIN,WAVE, PU,PD
      DOUBLE PRECISION TU,TD,QIJ,WIDTH
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      DO ITRAC = 1,VAR%NTRAC
        TSCEXP%ADR(ITRAC)%P%TYPR='Q'
      ENDDO
!
      DO JPAIR = 1,GEO%NPAIRS
        WAVE = GEO%PAIRS(JPAIR)%WAVE
        IF( WAVE.NE.1 ) CYCLE
!
!       ~~~> RECORDED FLOW THROUGH THE PAIR
        QIJ = GEO%RELAX(JPAIR,1)%VLAX(1)
        WIDTH = GEO%PAIRS(JPAIR)%WIDTH
!
!       ~~~> NODE NUMBERS ON THE LOCAL MESH DEPENDING ON THE FLUX
        IF( QIJ.GE.0.D0 ) THEN
          PU = GEO%PAIRS(JPAIR)%PU
          PD = GEO%PAIRS(JPAIR)%PD
        ELSE
          PU = GEO%PAIRS(JPAIR)%PD
          PD = GEO%PAIRS(JPAIR)%PU
        ENDIF
!
!       ~~~> APPLY CHANGES TO THE DOWNSTREAM MASS CONSERVATION TERMS
        IF( PD.EQ.0 ) THEN
!         ADDING THE MASS OF TRACER TO THE POND
          DO ITRAC = 1,VAR%NTRAC
            GEO%POND%SUMT(ITRAC) = GEO%POND%SUMT(ITRAC) +
     &        VAR%T(ITRAC,PU)*ABS(QIJ)*WIDTH*DT
          ENDDO
        ELSEIF( GEO%IPID(PD).EQ.IPID ) THEN
          KPOIN = GEO%IPOIN(PD)
          IF( PU.EQ.0 ) THEN
            DO ITRAC = 1,VAR%NTRAC
              TSCEXP%ADR(ITRAC)%P%R(KPOIN) =
     &          TSCEXP%ADR(ITRAC)%P%R(KPOIN) + GEO%POND%T(ITRAC)
            ENDDO
          ELSE
            DO ITRAC = 1,VAR%NTRAC
              TSCEXP%ADR(ITRAC)%P%R(KPOIN) =
     &          TSCEXP%ADR(ITRAC)%P%R(KPOIN) + VAR%T(ITRAC,PU)
            ENDDO
          ENDIF
        ENDIF
        IF( PU.EQ.0 ) THEN
          DO ITRAC = 1,VAR%NTRAC
            GEO%POND%SUMT(ITRAC) = GEO%POND%SUMT(ITRAC) -
     &        GEO%POND%T(ITRAC)*ABS(QIJ)*WIDTH*DT
          ENDDO
        ENDIF
!
      ENDDO
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_WEI_TRACRATE
!
!======================================================================
!
      END MODULE OBS_WEIR
