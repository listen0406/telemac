!> @brief Module containing all subroutines to deal with obstacles
!!        defined as pumps, or active pipes through which fluxes
!!        are controlled.
      MODULE OBS_PUMP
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
      TYPE OBJ_PUMP
!
        DOUBLE PRECISION QCONST,ACTOFF,LEVELS(2),
     &     CDIAM,CSING,CFRIC,LONG
        CHARACTER(LEN=32) NPOND(2)
        LOGICAL :: ACTIVE = .FALSE.
!
        INTEGER :: NWORD = 11
        CHARACTER(LEN=32) :: KWORD(11) = (/
     &    'CONSTANT FLOWRATE               ' ,  !  1: QCONST
     &    'OFFSET FOR ACTIVATION           ' ,  !  2: ACTOFF
     &    'ELEVATION OF EACH OPENING       ' ,  !  3: LEVELS(2)
!    &    '--------------------------------' ,  !   :
     &    'DIAMETER                        ' ,  !  4: CDIAM
     &    'LENGTH OF THE PIPE              ' ,  !  5: LONG
!    &    '--------------------------------' ,  !   :
     &    'TOTAL HEAD LOSS COEFFICIENT     ' ,  !  6: CSING
     &    'STRICKLER COEFFICIENT FOR PIPE  ' ,  !  7: CFRIC
!    &    '--------------------------------' ,  !   :
     &    'TIME RELAXATION FACTOR          ' ,  !  8: GEO%ALAX
     &    'NUMBER OF RELAXATION STEPS      ' ,  !  9: GEO%NLAX
     &    'DISTANCE OF INFLUENCE           ' ,  ! 10: GEO%LINKS%RA,RB
     &    'NAME OF THE PAIRED STORAGE POND ' /) ! 11: NPOND(2)
!    &    '--------------------------------'    !   :
!
        TYPE(OBJ_OBSTACLE)  :: GEO
        TYPE(OBJ_VARIABLES) :: VAR
!
      END TYPE OBJ_PUMP
!
!=======================================================================
!
!       2) COMMON VARIABLES
!
!     NOTE:
!
!-----------------------------------------------------------------------
!
      INTEGER :: N_PUMPS = 0
      TYPE(OBJ_PUMP), ALLOCATABLE, DIMENSION(:) :: OBS_PMP
!
!=======================================================================
!
      CONTAINS
!
!=======================================================================
!
!> @brief Hydraulics' laws applicable to pumps.
!!
!! @par Reference
!! DISCHARGE LAW FOR
!!
!! @param[in]     AT   CURRENT TIME IN SECOND
!! @param[in]     LT   CURRENT TIME ITERATION (FROM 0 AT THE START)
!! @param[in]     GRAV GRAVITY
!! @param[in]     J    OBSTACLE J
!! @param[in]     SLI  WATER SURFACE LEVEL INLET SIDE OF PUMP
!! @param[in]     SLO  WATER SURFACE LEVEL OUTLET SIDE OF PUMP
!! @param[in]     LDI  DYNAMIC LOAD ON THE INLET SIDE OF THE PUMP
!! @param[in]     LDO  DYNAMIC LOAD ON THE OUTLET SIDE OF THE PUMP
      DOUBLE PRECISION FUNCTION GET_PMP_HYDRAULICS
     &( AT,LT,GRAV,J,SLI,SLO,LDI,LDO )
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: LT,J
      DOUBLE PRECISION, INTENT(IN) :: AT,GRAV,LDI,LDO
      DOUBLE PRECISION, INTENT(IN) :: SLI,SLO
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER FTYP
      DOUBLE PRECISION Q,
     &   AREA,CFRIC,CDIAM,
     &   HO,HI,WDI,WDO,KI,PI,TWOTHIRDS,FOURTHIRDS,
     &   LONG
!
!-----------------------------------------------------------------------
!
      PI = 4.D0*ATAN(1.D0)
      TWOTHIRDS  = 2.D0/3.D0
      FOURTHIRDS = 4.D0/3.D0
      CFRIC = OBS_PMP(J)%CFRIC
      LONG = OBS_PMP(J)%LONG
!     _________________________________________________________________
!     DEFAULT
      FTYP = 0
      Q = 0.D0
!
!     _________________________________________________________________
!     COMPUTE DEPTH DEPENDANT HEIGHTS (AND PROJECTIONS ?)
!
!     &    '--------------------------------' ,  !   :
!     &    'BOTTOM ELEVATION OF EACH OPENING' ,  !  2: LEVELS(2)
!
!
!     H ALWAYS POSITIVE
      HI = SLI + LDI ! Total head
      HO = SLO + LDO
      WDI = SLI-OBS_PMP(J)%LEVELS(1) ! Water depth
      WDO = SLO-OBS_PMP(J)%LEVELS(2)
!
!     _________________________________________________________________
!     COMPUTE WETTED SECTION AREA
!
!     &    '--------------------------------' ,  !   :
!     &    'DIAMETER                        ' ,  !  5: CDIAM
!     &    'OPENING HEIGTH                  ' ,  !  6: CHAUT(2)
!           0:CIRCULAR ; 1:RECTANGULAR/TRAPEZOIDALE ; 2:
!
      CDIAM = OBS_PMP(J)%CDIAM
!
      AREA = CDIAM*CDIAM * PI * 0.25D0
!     _________________________________________________________________
!     COMPUTE CUMULATIVE HEAD LOSS
!
!     &    '--------------------------------' ,  !   :
!     &    'FRICTION LOSS COEFFICIENT       ' ,  !  2: CFRIC
!
      CFRIC = OBS_PMP(J)%CFRIC
!
      OBS_PMP(J)%ACTIVE = OBS_PMP(J)%ACTIVE .OR.
     $    (SLI-SLO) > OBS_PMP(J)%ACTOFF
      OBS_PMP(J)%ACTIVE = OBS_PMP(J)%ACTIVE .AND.
     $    WDI > 0.0 
      IF (OBS_PMP(J)%ACTIVE) THEN
!     _________________________________________________________________
!     PUMPING STATIONS (CERFACS)
         Q = OBS_PMP(J)%QCONST
      ENDIF   ! ( HI.GT.0.D0 )
!
      GET_PMP_HYDRAULICS = Q
!
!-----------------------------------------------------------------------
!
      RETURN
      END FUNCTION GET_PMP_HYDRAULICS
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
      SUBROUTINE READ_FIC_PMP_SETTINGS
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
      OBS_PMP(J)%GEO%ALAX = 0.5D0
      OBS_PMP(J)%GEO%NLAX = 5
      OBS_PMP(J)%GEO%LINKS%RA = OBS_PMP(J)%GEO%EPAI
      OBS_PMP(J)%GEO%LINKS%RB = OBS_PMP(J)%GEO%EPAI
      OBS_PMP(J)%NPOND = ''
      OBS_PMP(J)%GEO%PONDID = 0
      OBS_PMP(J)%CFRIC = 100.D0
      OBS_PMP(J)%CSING = 0.D0
      OBS_PMP(J)%CDIAM = 1.D0
      OBS_PMP(J)%LEVELS = 0.D0
      OBS_PMP(J)%LONG = 1.D0
      OBS_PMP(J)%ACTIVE = .FALSE.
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
      DO I=1,OBS_PMP(J)%NWORD
        K5 = VERIFY(OBS_PMP(J)%KWORD(I), ' ', BACK=.TRUE.)
        IF(OBS_PMP(J)%KWORD(I)(1:K5).EQ.STRING(K1:K2)) THEN
          K = I
        ENDIF
      ENDDO
!     _________________________________________________________________
!     SET THE VALUE OF THAT KEYWORD
!
      IF(K.EQ.1) THEN
        READ(STRING(K3:K4),*) OBS_PMP(J)%QCONST
      ELSEIF(K.EQ.2) THEN
        READ(STRING(K3:K4),*) OBS_PMP(J)%ACTOFF
      ELSEIF(K.EQ.3) THEN
!       PARSE ARRAY OF ';'-SEPARATED VALUES
!       1. COUNT ';' AND REPLACE BY SPACES
        STRING(K4+1:K4+1) = ';'
        I = 1
        K2 = INDEX(STRING(1:K4+1), ';', BACK=.TRUE.)
        K1 = INDEX(STRING(K3:K4+1), ';') + K3 - 1
        DO WHILE(K1.LT.K2)
          I = I + 1
          STRING(K1:K1) = ' '
          K1 = INDEX(STRING(K1+1:K4+1), ';') + K1
        ENDDO
!       2. READ SINGLE OR PAIRED VALUES
        IF(I.EQ.1) THEN
          READ(STRING(K3:K4),*) OBS_PMP(J)%LEVELS(1)
          OBS_PMP(J)%LEVELS(2) = OBS_PMP(J)%LEVELS(1)
        ELSEIF(I.EQ.2) THEN
          READ(STRING(K3:K4),*) OBS_PMP(J)%LEVELS(:)
        ELSE
          GOTO 101
        ENDIF
      ELSEIF(K.EQ.4) THEN
        READ(STRING(K3:K4),*) OBS_PMP(J)%CDIAM
      ELSEIF(K.EQ.5) THEN
        READ(STRING(K3:K4),*) OBS_PMP(J)%LONG
      ELSEIF(K.EQ.6) THEN
        READ(STRING(K3:K4),*) OBS_PMP(J)%CSING
      ELSEIF(K.EQ.7) THEN
        READ(STRING(K3:K4),*) OBS_PMP(J)%CFRIC
      ELSEIF(K.EQ.8) THEN
        READ(STRING(K3:K4),*) OBS_PMP(J)%GEO%ALAX
      ELSEIF(K.EQ.9) THEN
        READ(STRING(K3:K4),*) OBS_PMP(J)%GEO%NLAX
      ELSEIF(K.EQ.10) THEN
!       PARSE ARRAY OF ';'-SEPARATED VALUES
!       1. COUNT ';' AND REPLACE BY SPACES
        STRING(K4+1:K4+1) = ';'
        I = 1
        K2 = INDEX(STRING(1:K4+1), ';', BACK=.TRUE.)
        K1 = INDEX(STRING(K3:K4+1), ';') + K3 - 1
        DO WHILE(K1.LT.K2)
          I = I + 1
          STRING(K1:K1) = ' '
          K1 = INDEX(STRING(K1+1:K4+1), ';') + K1
        ENDDO
!       2. READ SINGLE OR PAIRED VALUES
        IF(I.EQ.1) THEN
          READ(STRING(K3:K4),*) OBS_PMP(J)%GEO%LINKS%RA
          OBS_PMP(J)%GEO%LINKS%RB = OBS_PMP(J)%GEO%LINKS%RA
        ELSEIF(I.EQ.2) THEN
          READ(STRING(K3:K4),*)
     &      OBS_PMP(J)%GEO%LINKS%RA,OBS_PMP(J)%GEO%LINKS%RB
        ELSE
          GOTO 101
        ENDIF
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
          OBS_PMP(J)%NPOND(1)(1:) = TRIM(STRING(K3:K4))
          OBS_PMP(J)%GEO%PONDID = -1
        ELSE
!         BOTH ARE PONDS
          OBS_PMP(J)%NPOND(1)(1:) = TRIM(STRING(K3:K1-1))
          OBS_PMP(J)%NPOND(2)(1:) = TRIM(STRING(K1:K4))
          OBS_PMP(J)%GEO%PONDID = -2
        ENDIF
      ELSE
        GOTO 201
      ENDIF
!
      GOTO 100
!
 101  CONTINUE
      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_PMP_SETTINGS'
      WRITE(LU,*) '    THE PUMP DEFINITION IS EXPECTING SINGLE'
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
!!        GET_PMP_HYDRAULICS multiple times.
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
      SUBROUTINE GET_PMP_FLOWSRCE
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
      INTEGER PA,PB,NT,JPOIN,KMATE,I
      LOGICAL COMPUTE
      DOUBLE PRECISION SLI,SLO,QIJ,UI,UO,VI,VO,UVI,UVO
!
!-----------------------------------------------------------------------
!
      NT = GEO%NPOIN
      JPOIN = 0
      KMATE = 0
!
!     _________________________________________________________________
!
!     ~~~> UPSTREAM AND DOWNSTREAM LEVELS AND DYNAMIC LOADS
      PA = GEO%LINKS%PA
      IF(PA.EQ.0) THEN
        SLI = OBS_PND(GEO%PONDID(1))%WLVL
        UI = 0.D0
        VI = 0.D0
      ELSE
        SLI = S_SMOOTH(PA,VAR%H,NT,GEO) + S_SMOOTH(PA,VAR%Z(1,1),NT,GEO)
        UI = S_SMOOTH( PA,VAR%U,NT,GEO )
        VI = S_SMOOTH( PA,VAR%V,NT,GEO )
      ENDIF
!
      PB = GEO%LINKS%PB
      IF(PB.EQ.0) THEN
        SLO = OBS_PND(GEO%PONDID(2))%WLVL
        UO = 0.D0
        VO = 0.D0
      ELSE
        SLO = S_SMOOTH(PB,VAR%H,NT,GEO) + S_SMOOTH(PB,VAR%Z(1,1),NT,GEO)
        UO = S_SMOOTH(PB,VAR%U,NT,GEO)
        VO = S_SMOOTH(PB,VAR%V,NT,GEO)
      ENDIF
!
      UVI = (UI**2+VI**2)/(2.D0*GRAV)
      UVO = (UO**2+VO**2)/(2.D0*GRAV)
!
!     _________________________________________________________________
!
!     ~~~> HARSH CHECKING FOR CONSISTENCY OF LEVELS
      COMPUTE = SLI.GT.OBS_PMP(GEO%OBJ)%LEVELS(1)
!     _________________________________________________________________
!
!       ~~~> TARGET DISCHARGE
      IF(COMPUTE) THEN
        QIJ = GET_PMP_HYDRAULICS(AT,LT,GRAV,GEO%OBJ,SLI,SLO,UVI,UVO)
      ELSE
        QIJ = 0.D0
      ENDIF
      QIJ = T_SMOOTH(QIJ,0,'Q  ',GEO)
      IF(ABS(QIJ).LT.1.D-13) RETURN
!
!     _________________________________________________________________
!
!       ~~~> APPLY CHANGES TO THE CONTINUITY SOURCE TERMS
      IF(PA.EQ.0) THEN
        OBS_PND(GEO%PONDID(1))%SUMV =
     &    OBS_PND(GEO%PONDID(1))%SUMV-QIJ*DT
      ELSE
        DO KMATE=1,GEO%MATES(1)%DIMS
          I = GEO%MATES(1)%S(KMATE)
          IF(GEO%IPID(I).EQ.IPID) THEN
            JPOIN = GEO%IPOIN(I)
            SMH(JPOIN) = SMH(JPOIN) - QIJ/GEO%MATES(1)%W(KMATE)
            SUMQ(JPOIN) = SUMQ(JPOIN) - QIJ
     &        * GEO%SURFAC(I)/GEO%MATES(1)%W(KMATE)
          ENDIF
          GEO%MATES(1)%Q(KMATE) = - QIJ
     &        * GEO%SURFAC(I)/GEO%MATES(1)%SUMA
        ENDDO
      ENDIF
      IF(PB.EQ.0) THEN
        OBS_PND(GEO%PONDID(2))%SUMV =
     &    OBS_PND(GEO%PONDID(2))%SUMV+QIJ*DT
      ELSE
        DO KMATE=1,GEO%MATES(2)%DIMS
          I = GEO%MATES(2)%S(KMATE)
          IF(GEO%IPID(I).EQ.IPID) THEN
            JPOIN = GEO%IPOIN(I)
            SMH(JPOIN) = SMH(JPOIN) + QIJ/GEO%MATES(2)%W(KMATE)
            SUMQ(JPOIN) = SUMQ(JPOIN) + QIJ
     &        * GEO%SURFAC(I)/GEO%MATES(2)%W(KMATE)
          ENDIF
          GEO%MATES(2)%Q(KMATE) = + QIJ
     &        * GEO%SURFAC(I)/GEO%MATES(2)%SUMA
        ENDDO
      ENDIF
!
!     _________________________________________________________________
!
!       ~~~> APPLY CHANGES TO THE MOMENTUM SOURCE TERMS
!
!       ~~~> SUMS UP FOR WRITE UP
!
      IF(ENTET) THEN
        WRITE(LU,4020) GEO%NAME(1:8),QIJ
      ENDIF
4020  FORMAT(10X,'DISCHARGE THROUGH ',A12,': ', G16.7 ,' M3/S')

!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_PMP_FLOWSRCE
!
!=======================================================================
!
!> @brief Set the 1D tracer transfer through all PAIRs, given a
!!        computed flow by GET_PMP_FLOWSRCE.
!!
!! @param[in,out] GEO    GEOMETRY ASSOCIATED TO AN OBSTACLE
!! @param[in,out] VAR    TELEMAC VARIABLES ASSOCIATED TO AN OBSTACLE
!! @param[in,out] TSCEXP SOURCE TERM FOR THE TRACER CONSERVATION EQUATION
!! @param[in]     DT     TIME STEP IN SECONDS
!! @param[in]     SUMQ   SUM OF ALL DISCHANRGES INTO ONE NODE, FOR EACH NODE
!! @param[in]     NPOIN  NUMBER OF NODES IN THE 2D MESH
!! @param[in]     ENTET  WHETHER OR NOT TO PARTICIPATE IN THE PRINTOUT LISTING
      SUBROUTINE GET_PMP_TRACSRCE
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
      INTEGER IA,IB,PA,PB,ITRAC,IPLAN,JPOIN,KPOIN,IMATE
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

!     _________________________________________________________________
!
!     ~~~> RECORDED FLOW THROUGH THE PUMP
      QIJ = GEO%RELAX(1,1)%VLAX(1)
      IF(ABS(QIJ).LT.1.D-13) RETURN
!
!     _________________________________________________________________
!
!     ~~~> NODE NUMBERS ON THE LOCAL MESH DEPENDING ON THE FLUX
      IF(QIJ.GE.0.D0) THEN
        IA = 1
        PA = GEO%LINKS%PA
        IB = 2
        PB = GEO%LINKS%PB
      ELSE
        IB = 1
        PB = GEO%LINKS%PA
        IA = 2
        PA = GEO%LINKS%PB
      ENDIF
!
!     _________________________________________________________________
!
!     ~~~> APPLY CHANGES TO THE DOWNSTREAM MASS CONSERVATION TERMS
      IF(PB.EQ.0 .AND. PA.EQ.0) THEN
!       > DOWNSTREAM AND UPSTREAM ARE PONDS
        DO ITRAC=1,VAR%NTRAC
          OBS_PND(GEO%PONDID(IB))%SUMT(ITRAC) =
     &      OBS_PND(GEO%PONDID(IB))%SUMT(ITRAC) +
     &      OBS_PND(GEO%PONDID(IA))%T(ITRAC)*ABS(QIJ)*DT
        ENDDO
      ELSEIF(PB.EQ.0) THEN
!       > DOWNSTREAM IS A POND AND UPSTREAM IS NOT
        DO ITRAC=1,VAR%NTRAC
          TIJ = 0.D0
          DO JPOIN=1,GEO%MATES(IA)%DIMS
            IMATE = GEO%MATES(IA)%S(JPOIN)
            IF(VAR%NPLAN.EQ.1 .OR. VAR%H(IMATE).LT.1.D-13) THEN
              TIK = VAR%T(ITRAC,IMATE,1)
            ELSE
              TIK = 0.D0
              DO IPLAN=1,VAR%NPLAN-1
                TIK = TIK +
     &        (VAR%T(ITRAC,IMATE,IPLAN+1) + VAR%T(ITRAC,IMATE,IPLAN))*
     &        (VAR%Z(IMATE,IPLAN+1) - VAR%Z(IMATE,IPLAN))
              ENDDO
              TIK = 0.5D0 * TIK / MAX(1.D-13,
     &          VAR%Z(IMATE,VAR%NPLAN)-VAR%Z(IMATE,1))
            ENDIF
            TIJ = TIJ + TIK * ABS(GEO%MATES(IA)%Q(JPOIN))
            IF( MOD(VAR%C(ITRAC),7).EQ.0 ) THEN
!           > FV MASSES UPSTREAM IN 2D ONLY
              IF(GEO%IPID(IMATE).EQ.IPID) THEN
                KPOIN = GEO%IPOIN(IMATE)
                TSCEXP%ADR(ITRAC)%P%R(KPOIN) =
     &            TSCEXP%ADR(ITRAC)%P%R(KPOIN)
     &            - TIK * ABS(GEO%MATES(IA)%Q(JPOIN))
              ENDIF
            ENDIF
          ENDDO
          OBS_PND(GEO%PONDID(IB))%SUMT(ITRAC) =
     &      OBS_PND(GEO%PONDID(IB))%SUMT(ITRAC) + TIJ * DT
        ENDDO
      ELSEIF(PA.EQ.0) THEN
!       > DOWNSTREAM IS NOT POND BUT UPSTREAM IS
        DO ITRAC=1,VAR%NTRAC
          TSCEXP%ADR(ITRAC)%P%TYPR='Q'
          TIJ = OBS_PND(GEO%PONDID(IA))%T(ITRAC)
!         > APPLIES THE CONCENTRATION COMING OUT OF THE PAIR
          DO JPOIN=1,GEO%MATES(IB)%DIMS
            IMATE = GEO%MATES(IB)%S(JPOIN)
            IF(GEO%IPID(IMATE).EQ.IPID) THEN
              TIK = TIJ
              IF(VAR%NPLAN.EQ.1) THEN
                IF( MOD(VAR%C(ITRAC),3).EQ.0 )
     &            TIK = TIJ - VAR%T(ITRAC,IMATE,1)
                IF( MOD(VAR%C(ITRAC),7).EQ.0 )
     &            TIK = TIJ * ABS(GEO%MATES(IB)%Q(JPOIN))
                KPOIN = GEO%IPOIN(IMATE)
                TSCEXP%ADR(ITRAC)%P%R(KPOIN) =
     &            TSCEXP%ADR(ITRAC)%P%R(KPOIN) + TIK
              ELSE
                DO IPLAN=1,VAR%NPLAN
                  KPOIN = GEO%IPOIN(IMATE) + (IPLAN-1)*VAR%MPOIN
                  TSCEXP%ADR(ITRAC)%P%R(KPOIN) =
     &              TSCEXP%ADR(ITRAC)%P%R(KPOIN) +
     &              ( TIK-VAR%T(ITRAC,IMATE,IPLAN) )
!     &               /( VAR%M(IMATE) + SUMQ(KPOIN)*DT )
                ENDDO
              ENDIF
            ENDIF
          ENDDO
        ENDDO
      ELSE
!       > NEITHER DOWNSTREAM NOR UPSTREAM ARE PONDS
        DO ITRAC=1,VAR%NTRAC
!         > COMPUTES THE CONCENTRATION ENTERING THE PAIR
          TSCEXP%ADR(ITRAC)%P%TYPR='Q'
          TIJ = 0.D0
          DO JPOIN=1,GEO%MATES(IA)%DIMS
            IMATE = GEO%MATES(IA)%S(JPOIN)
            IF(VAR%NPLAN.EQ.1 .OR. VAR%H(IMATE).LT.1.D-13) THEN
              TIK = VAR%T(ITRAC,IMATE,1)
            ELSE
              TIK = 0.D0
              DO IPLAN=1,VAR%NPLAN-1
                TIK = TIK +
     &    (VAR%T(ITRAC,IMATE,IPLAN+1) + VAR%T(ITRAC,IMATE,IPLAN))*
     &    (VAR%Z(IMATE,IPLAN+1) - VAR%Z(IMATE,IPLAN))
              ENDDO
              TIK = 0.5D0 * TIK / MAX(1.D-13,
     &          VAR%Z(IMATE,VAR%NPLAN)-VAR%Z(IMATE,1))
            ENDIF
            TIJ = TIJ + TIK * ABS(GEO%MATES(IA)%Q(JPOIN))
            IF( MOD(VAR%C(ITRAC),7).EQ.0 ) THEN
!           > FV MASSES UPSTREAM IN 2D ONLY
              IF(GEO%IPID(IMATE).EQ.IPID) THEN
                KPOIN = GEO%IPOIN(IMATE)
                TSCEXP%ADR(ITRAC)%P%R(KPOIN) =
     &            TSCEXP%ADR(ITRAC)%P%R(KPOIN)
     &            - TIK * ABS(GEO%MATES(IA)%Q(JPOIN))
              ENDIF
            ENDIF
          ENDDO
          TIK = TIJ
!         > APPLIES THE CONCENTRATION COMING OUT OF THE PAIR
          DO JPOIN=1,GEO%MATES(IB)%DIMS
            IMATE = GEO%MATES(IB)%S(JPOIN)
            IF(GEO%IPID(IMATE).EQ.IPID) THEN
              IF(VAR%NPLAN.EQ.1) THEN
                IF( MOD(VAR%C(ITRAC),7).NE.0 ) TIK = TIJ/ABS(QIJ)
                IF( MOD(VAR%C(ITRAC),3).EQ.0 )
     &            TIK = TIJ/ABS(QIJ) - VAR%T(ITRAC,IMATE,1)
                KPOIN = GEO%IPOIN(IMATE)
                TSCEXP%ADR(ITRAC)%P%R(KPOIN) =
     &            TSCEXP%ADR(ITRAC)%P%R(KPOIN) + TIK
              ELSE
                TIK = TIJ/ABS(QIJ)
                DO IPLAN=1,VAR%NPLAN
                  KPOIN = GEO%IPOIN(IMATE) + (IPLAN-1)*VAR%MPOIN
                  TSCEXP%ADR(ITRAC)%P%R(KPOIN) =
     &              TSCEXP%ADR(ITRAC)%P%R(KPOIN) +
     &              ( TIK-VAR%T(ITRAC,IMATE,IPLAN) )
!     &               /( VAR%M(IMATE) + SUMQ(KPOIN)*DT )
                ENDDO
              ENDIF
            ENDIF
          ENDDO
        ENDDO
      ENDIF
!     _________________________________________________________________
!
!     ~~~> APPLY CHANGES TO THE UPSTREAM MASS CONSERVATION TERMS
!
      IF(PA.EQ.0) THEN
        DO ITRAC=1,VAR%NTRAC
          OBS_PND(GEO%PONDID(IA))%SUMT(ITRAC) =
     &      OBS_PND(GEO%PONDID(IA))%SUMT(ITRAC) -
     &      OBS_PND(GEO%PONDID(IA))%T(ITRAC)*ABS(QIJ)*DT
        ENDDO
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_PMP_TRACSRCE
!
!=======================================================================
!
      END MODULE OBS_PUMP
