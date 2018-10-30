!                    ******************************
                     SUBROUTINE USER_LIMIT_SPECTRUM
!                    ******************************
!
     &(F     , FBOR  , LIFBOR, NPTFR , NPLAN , NF    ,  TETA , FREQ  ,
     & NPOIN2, NBOR  , AT    , LT    , DDC   , LIMSPE, FPMAXL, FETCHL,
     & SIGMAL, SIGMBL, GAMMAL, FPICL , HM0L  , APHILL, TETA1L, SPRE1L,
     & TETA2L, SPRE2L, XLAMDL, X ,Y  , KENT  , KSORT , NFO1  , NBI1  ,
     & FMTBI1, UV    , VV    , SPEULI, VENT  , VENSTA, GRAVIT,
     & PRIVE , NPRIV , SPEC  , FRA   , DEPTH , FRABL ,BOUNDARY_COLOUR,
     & IMP_FILE)
!
!***********************************************************************
! TOMAWAC
!***********************************************************************
!
!brief    USER LIMIT SPECTRUM.
!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| APHILL         |-->| BOUNDARY PHILLIPS CONSTANT
!| AT             |-->| COMPUTATION TIME
!| FMTBI1         |-->| BINARY FILE 1 FORMAT
!| BOUNDARY_COLOUR|-->| COLOUR OF BOUNDARY POINT (DEFAULT: ITS RANK)
!| DDC            |-->| DATE OF COMPUTATION BEGINNING
!| DEPTH          |-->| WATER DEPTH
!| F              |-->| VARIANCE DENSITY DIRECTIONAL SPECTRUM
!| FBOR           |<->| SPECTRAL VARIANCE DENSITY AT THE BOUNDARIES
!| FETCHL         |-->| BOUNDARY MEAN FETCH VALUE
!| FPICL          |-->| BOUNDARY PEAK FREQUENCY
!| FPMAXL         |-->| BOUNDARY MAXIMUM PEAK FREQUENCY
!| FRA            |<--| DIRECTIONAL SPREADING FUNCTION VALUES
!| FRABL          |-->| BOUNDARY ANGULAR DISTRIBUTION FUNCTION
!| FREQ           |-->| DISCRETIZED FREQUENCIES
!| GAMMAL         |-->| BOUNDARY PEAK FACTOR
!| GRAVIT         |-->| GRAVITY ACCELERATION
!| HM0L           |-->| BOUNDARY SIGNIFICANT WAVE HEIGHT
!| IMP_FILE       |-->| MESH FILE WITH THE IMPOSED SPECTRA
!| KENT           |-->| B.C.: A SPECTRUM IS PRESCRIBED AT THE BOUNDARY
!| KSORT          |-->| B.C.: FREE BOUNDARY: NO ENERGY ENTERING THE DOMAIN
!| LIFBOR         |-->| TYPE OF BOUNDARY CONDITION ON F
!| LIMSPE         |-->| TYPE OF BOUNDARY DIRECTIONAL SPECTRUM
!| LT             |-->| NUMBER OF THE TIME STEP CURRENTLY SOLVED
!| NBI1           |-->| LOGICAL UNIT NUMBER OF THE USER BINARY FILE
!| NBOR           |-->| GLOBAL NUMBER OF BOUNDARY POINTS
!| NF             |-->| NUMBER OF FREQUENCIES
!| NFO1           |-->| LOGICAL UNIT NUMBER OF THE USER FORMATTED FILE
!| NPLAN          |-->| NUMBER OF DIRECTIONS
!| NPOIN2         |-->| NUMBER OF POINTS IN 2D MESH
!| NPRIV          |-->| NUMBER OF PRIVATE ARRAYS
!| NPTFR          |-->| NUMBER OF BOUNDARY POINTS
!| PRIVE          |-->| USER WORK TABLE
!| SIGMAL         |-->| BOUNDARY SPECTRUM VALUE OF SIGMA-A
!| SIGMBL         |-->| BOUNDARY SPECTRUM VALUE OF SIGMA-B
!| SPEC           |<--| VARIANCE DENSITY FREQUENCY SPECTRUM
!| SPEULI         |-->| INDICATES IF B.C. SPECTRUM IS MODIFIED BY USER
!| SPRE1L         |-->| BOUNDARY DIRECTIONAL SPREAD 1
!| SPRE2L         |-->| BOUNDARY DIRECTIONAL SPREAD 2
!| TETA           |-->| DISCRETIZED DIRECTIONS
!| TETA1L         |-->| BOUNDARY MAIN DIRECTION 1
!| TETA2L         |-->| BOUNDARY MAIN DIRECTION 2
!| UV, VV         |-->| WIND VELOCITIES AT THE MESH POINTS
!| VENSTA         |-->| INDICATES IF THE WIND IS STATIONARY
!| VENT           |-->| INDICATES IF WIND IS TAKEN INTO ACCOUNT
!| X              |-->| ABSCISSAE OF POINTS IN THE MESH
!| XLAMDL         |-->| BOUNDARY WEIGHTING FACTOR FOR ANGULAR
!|                |   | DISTRIBUTION FUNCTION
!| Y              |-->| ORDINATES OF POINTS IN THE MESH
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE INTERFACE_TOMAWAC, EX_USER_LIMIT_SPECTRUM =>
     &                       USER_LIMIT_SPECTRUM
      USE DECLARATIONS_TOMAWAC, ONLY : UV2D,VV2D,PROF,FB_CTE,NPB
      USE DECLARATIONS_SPECIAL
      USE BND_SPECTRA
      USE BIEF_DEF, ONLY : BIEF_FILE
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-
!
      INTEGER, INTENT(IN)            :: NPTFR,NPLAN,NF,NPOIN2,LT,NPRIV
      INTEGER, INTENT(IN)            :: LIMSPE,KENT,KSORT,FRABL
      INTEGER, INTENT(IN)            :: NFO1,NBI1
      INTEGER, INTENT(IN)            :: LIFBOR(NPTFR),NBOR(NPTFR)
      INTEGER, INTENT(IN)            :: BOUNDARY_COLOUR(NPTFR)
      DOUBLE PRECISION, INTENT(IN)   :: TETA(NPLAN),FREQ(NF)
      DOUBLE PRECISION, INTENT(IN)   :: X(NPOIN2),Y(NPOIN2)
      DOUBLE PRECISION, INTENT(IN)   :: UV(*),VV(*)
      DOUBLE PRECISION, INTENT(INOUT):: SPEC(NF)
      DOUBLE PRECISION, INTENT(IN)   ::PRIVE(NPOIN2,NPRIV),DEPTH(NPOIN2)
      DOUBLE PRECISION, INTENT(IN)   :: AT,DDC,FPMAXL,FETCHL,SIGMAL
      DOUBLE PRECISION, INTENT(IN)   :: GAMMAL,FPICL, SIGMBL
      DOUBLE PRECISION, INTENT(IN)   :: HM0L  , APHILL,TETA1L,SPRE1L
      DOUBLE PRECISION, INTENT(IN)   :: SPRE2L,XLAMDL,TETA2L
      DOUBLE PRECISION, INTENT(IN)   :: GRAVIT
      LOGICAL,          INTENT(IN)   :: SPEULI, VENT, VENSTA
      CHARACTER(LEN=8), INTENT(IN)   :: FMTBI1
      TYPE(BIEF_FILE), INTENT(IN)    :: IMP_FILE
      DOUBLE PRECISION, INTENT(INOUT):: F(NPOIN2,NPLAN,NF), FRA(NPLAN)
      DOUBLE PRECISION, INTENT(INOUT):: FBOR(NPTFR,NPLAN,NF)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-
!
      INTEGER NPCL
      PARAMETER (NPCL=21)
      INTEGER IFF,IPLAN,IPTFR,NPCLI
      DOUBLE PRECISION AT1,AT2,COEF2,ATT,C,FCL1,FCL2,COEF
      DOUBLE PRECISION CL1(12,25,NPCL),CL2(12,25,NPCL)
      INTEGER IFRM,IFRP,NBP,NBM,NENR,NPB2(NPCL),IP,I
!
      SAVE AT1,AT2,CL1,CL2,NENR,NPCLI,NPB2
!
!-----------------------------------------------------------------------
!
      IF (LT.EQ.0) THEN
        REWIND NFO1
        READ(NFO1,1000) NPCLI
        IF (NPCLI.NE.0) THEN
          READ(NFO1,2000) (NPB2(I),I=1,NPCLI)
          READ(NFO1,3000) AT1
          ATT=AT1
          CALL TEMP(AT1,ATT,DDC)
          IF (AT1.GT.AT) THEN
            PRINT*,'ERREUR DEMARAGE LECTURE',AT1,AT
            CALL PLANTE(0)
          ENDIF
50        CONTINUE
          DO 40 IP=1,NPCLI
            READ(NFO1,4000) ((CL1(I,IFF,IP),I=1,NPLAN),IFF=1,NF)
40        CONTINUE
          READ(NFO1,3000) AT2
          ATT=AT2
          CALL TEMP(AT2,ATT,DDC)
          IF (AT2.LT.AT) THEN
            AT1=AT2
            GOTO 50
          ENDIF
          DO 60 IP=1,NPCLI
            READ(NFO1,4000) ((CL2(I,IFF,IP),I=1,NPLAN),IFF=1,NF)
60        CONTINUE
          NENR=2
        ENDIF !NPCLI.NE.0
      ELSE !LT.EQ.0
        IF (NPCLI.NE.0) THEN
          IF (AT.GT.AT2) THEN
            AT1=AT2
            CALL OV('X=Y     ', CL1 , CL2 , CL1 , C , 300*NPCLI)
            PRINT*,'NOUVEL ENREGISTREMENT LIMWAC'
            READ(NFO1,3000) AT2
            NENR=NENR+1
            ATT=AT2
            CALL TEMP(AT2,ATT,DDC)
            IF (AT2.LT.AT) THEN
              PRINT*,'LIMWAC : ON SAUTE 2 ENREGISTREMENT',AT,AT2
              CALL PLANTE(0)
            ENDIF
            DO 70 IP=1,NPCLI
              READ(NFO1,4000) ((CL2(I,IFF,IP),I=1,NPLAN),IFF=1,NF)
 70         CONTINUE
          ENDIF
        ENDIF
      ENDIF
      COEF=(AT-AT1)/(AT2-AT1)
      DO 5 IP=1,NPCLI-1
        IFRP=NPCLI-IP+1
        IFRM=NPCLI-IP
        NBP=NPB2(IFRP)
        NBM=NPB2(IFRM)
        IF (NBP.GT.NBM) NBM=NPTFR
        DO 10 IPTFR=NBP,NBM
          DO 20 IPLAN=1,NPLAN
            DO 30 IFF=1,NF
              IF (LIFBOR(IPTFR).EQ.KENT) THEN
                COEF2=REAL(IPTFR-NBM)/REAL(NBP-NBM)
                FCL1=CL1(IPLAN,IFF,IFRM)+COEF2*
     &            (CL1(IPLAN,IFF,IFRP)-CL1(IPLAN,IFF,IFRM))
                FCL2=CL2(IPLAN,IFF,IFRM)+COEF2*
     &            (CL2(IPLAN,IFF,IFRP)-CL2(IPLAN,IFF,IFRM))
                FBOR(IPTFR,IPLAN,IFF)=FCL1+(FCL2-FCL1)*COEF
              ENDIF
30          CONTINUE
20        CONTINUE
10      CONTINUE
 5    CONTINUE
1000  FORMAT(I5)
2000  FORMAT(21I5)
3000  FORMAT(f9.1)
4000  FORMAT(5G16.7)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
