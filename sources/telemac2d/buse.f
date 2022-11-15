!                   ***************
                    SUBROUTINE BUSE
!                   ***************
!
     &(RELAXB,NBUSE,ENTBUS,SORBUS,GRAV,
     & H,ZF,DBUS,LRGBUS,HAUBUS,CLPBUS,
     & ALTBUS,CSBUS,CEBUS,ANGBUS,LBUS,
     & NTRAC,T,TBUS,UBUS,VBUS,U,V,ENTET,
     & CV,C56,CV5,C5,CTRASH,FRICBUS,LONGBUS,
     & CIRC,DELBUS,OPTBUSE,V2DPAR,DT,SECBUS,MAXSOURCE,
     & NPTSCE,NPOIN2,KSCE)
!
!***********************************************************************
! TELEMAC2D   V7P3
!***********************************************************************
!
!Brief    TREATS CULVERTS/TUBES (OR BRIDGES) IN CHARGE
!         OR WITH FREE SURFACE
!
!History  C. COULET (ARTELIA)
!+        23/05/2012
!+     First version.
!+
!
!History  U.H.MERKEL
!+        17/07/2012
!+        V6P2
!+     Adaptation to NAG.
!
!History  J-M HERVOUET (LNHE)
!+        27/07/2012
!+        V6P2
!+     Correction in parallel.
!
!History  C. COULET (ARTELIA)
!+        23/04/2013
!+        V6P3
!+     Correction of a bug.
!+     Sometimes SECT=0 and DBUS<>0 due to relaxation
!
!History A. LEROY (LNHE)
!+       M.J. TELES (ANTEA GROUP)
!+       S. SMOLDERS (FLANDERS HYDRAULICS RESEARCH)
!+        17/11/2015
!+        V7P2
!+     Adding more variables and more equations, more types of flows
!
!history  J,RIEHME (ADJOINTWARE)
!+        November 2016
!+        V7P2
!+   Replaced EXTERNAL statements to parallel functions / subroutines
!+   by the INTERFACE_PARALLEL
!
!History A. LEROY (LNHE)
!+        11/09/2017
!+        V7P3
!+     Correct the formulation 1 (Carlier) so that it falls back to a
!+     siphon formula when necessary
!History M. SECHER
!+       T. VIARD
!+       L. MESQUITA (CIH)
!+        04/07/2022
!+        V8PX
!+     Correct negative square roots in both formulations, add flow 
!+     type 1 in option 2 and circular culverts areas and perimeters.
!+     Delete mean culvert I.L., replaced by inlet or outlet I.L.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| ALTBUS         |-->| ELEVATIONS OF CULVERTS
!| ANGBUS         |-->| ANGLE OF CULVERTS WITH AXIS OX.
!| C5             |-->| CORRECTION COEFFICIENT FOR FLOW TYPE 5
!| C56            |-->| COEFFICIENT TO DIFFERENTIATE BETWEEN FLOW TYPE 5
!|                |   | AND 6
!| CEBUS          |-->| HEAD LOSS COEFFICIENT WHEN WORKING AS AN INFLOW
!| CIRC           |-->| CULVERT ROUND (=1) OR RECTANGULAR (=0)
!| CLPBUS         |-->| INTEGER FLAG FOR FLOW DIRECTION (VALVE)
!|                |   | 0 - BOTH DIRECTIONS
!|                |   | 1 - ONLY FROM ENTRY TO EXIT
!|                |   | 2 - ONLY FROM EXIT TO ENTRY
!|                |   | 3 - NO FLOW
!| CSBUS          |-->| HEAD LOSS COEFFICIENT WHEN WORKING AS AN OUTFLOW
!| CTRASH         |-->| HEAD LOSS COEFFICIENT FOR TRASH SCREEN
!| CV             |-->| HEAD LOSS COEFFICIENT OF VALVE
!| CV5            |-->| CORRECTION COEFFICIENT FOR FLOW TYPE 5
!| DBUS           |<->| DISCHARGE OF CULVERTS
!| DELBUS         |-->| ANGLE OF THE PIPES WITH THE VERTICAL-0:HOR/90:VER
!| DT             |-->| TIME STEP
!| ENTET          |-->| IF YES, PRINTING INFORMATION ON LISTING
!| ENTBUS         |-->| INDICES OF ENTRY OF CULVERTS IN GLOBAL NUMBERING
!| FRICBUS        |-->| MANNING COEFFICIENT FOR WATER FLOWING
!|                |   | OVER CULVERT MATERIAL (OPT2)
!| GRAV           |-->| GRAVITY
!| H              |-->| DEPTH
!| LBUS           |-->| LINEAR HEAD LOSS OF CULVERTS (OPT1)
!| LONGBUS        |-->| LENGTH OF CULVERTS (OPT2)
!| NBUSE          |-->| NUMBER OF CULVERTS
!| NTRAC          |-->| NUMBER OF TRACERS
!| OPTBUSE        |-->| OPTION FOR THE TREATMENT OF CULVERTS
!| RELAXB         |-->| RELAXATION COEFFICIENT
!| SECBUS         |<->| SECTION OF THE CULVERT
!| SORBUS         |-->| INDICES OF CULVERTS EXITS IN GLOBAL NUMBERING
!| T              |-->| BLOCK OF TRACERS
!| TBUS           |<->| VALUES OF TRACERS AT CULVERTS EXTREMITY
!| U              |-->| X-COMPONENT OF VELOCITY
!| UBUS           |<->| VELOCITY U AT CULVERTS EXTREMITY
!| V              |-->| Y-COMPONENT OF VELOCITY
!| V2DPAR         |-->| INTEGRAL OF BASES AFTER ASSEMBLING IN PARALLEL
!| VBUS           |<->| VELOCITY V AT CULVERTS EXTREMITY
!| ZF             |-->| ELEVATION OF BOTTOM
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL, ONLY : P_MAX,P_MIN
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER          , INTENT(IN)    :: NBUSE,NTRAC
      INTEGER          , INTENT(IN)    :: ENTBUS(NBUSE),SORBUS(NBUSE)
      LOGICAL          , INTENT(IN)    :: ENTET
      DOUBLE PRECISION , INTENT(IN)    :: RELAXB,GRAV,DT
      DOUBLE PRECISION , INTENT(INOUT) :: UBUS(2,NBUSE),VBUS(2,NBUSE)
      DOUBLE PRECISION , INTENT(INOUT) :: DBUS(NBUSE),SECBUS(NBUSE)
      TYPE(BIEF_OBJ)   , INTENT(INOUT) :: TBUS
      DOUBLE PRECISION , INTENT(IN)    :: ANGBUS(NBUSE,2),LBUS(NBUSE)
      DOUBLE PRECISION , INTENT(IN)    :: CEBUS(NBUSE,2),CSBUS(NBUSE,2)
      DOUBLE PRECISION , INTENT(IN)    :: ALTBUS(NBUSE,2)
      DOUBLE PRECISION , INTENT(IN)    :: LRGBUS(NBUSE),HAUBUS(NBUSE,2)
      INTEGER          , INTENT(IN)    :: CLPBUS(NBUSE),CIRC(NBUSE)
      DOUBLE PRECISION , INTENT(IN)    :: DELBUS(NBUSE,2)
      DOUBLE PRECISION , INTENT(IN)    :: H(*),ZF(*),U(*),V(*)
      TYPE(BIEF_OBJ)   , INTENT(IN)    :: T
      DOUBLE PRECISION , INTENT(IN)    :: CV(NBUSE),C56(NBUSE)
      DOUBLE PRECISION , INTENT(IN)    :: CV5(NBUSE),C5(NBUSE)
      DOUBLE PRECISION , INTENT(IN)    :: CTRASH(NBUSE),FRICBUS(NBUSE)
      DOUBLE PRECISION , INTENT(IN)    :: LONGBUS(NBUSE)
      INTEGER          , INTENT(IN)    :: OPTBUSE
      TYPE(BIEF_OBJ)   , INTENT(IN)    :: V2DPAR
      INTEGER          , INTENT(IN)    :: MAXSOURCE
      INTEGER, INTENT(IN), OPTIONAL    :: NPTSCE,NPOIN2
      INTEGER, INTENT(IN), OPTIONAL    :: KSCE(MAXSOURCE)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER N,I1,I2,ITRAC
      CHARACTER(LEN=18) FTYP
      CHARACTER(LEN=8) FORMULA_NAME
      INTEGER VOFFSET
!
      DOUBLE PRECISION L,LARG,HAUT1,HAUT2,HAUT,TETA,TETAM
      DOUBLE PRECISION SCRIT, SLOPE
      DOUBLE PRECISION CD, K 
      DOUBLE PRECISION S1,S2,CE1,CE2,CS1,CS2,Q,QMAX1,QMAX2
      DOUBLE PRECISION RD1,RD2,RD
      DOUBLE PRECISION RADI1,RADI2,RADI
      DOUBLE PRECISION FRIC,LONG,HAST,RAYON,TRASH,PERIM
      DOUBLE PRECISION CORR56,CORRV5,VALVE,CORR5,CIR
!
      DOUBLE PRECISION PI
      DOUBLE PRECISION TWOTHIRDS,FOURTHIRDS
      DOUBLE PRECISION D1,D2,H1,H2
!
      INTRINSIC SQRT,COS,SIN,MIN,MAX,ABS,ACOS
!
!-----------------------------------------------------------------------
!
      PI = 4.D0*ATAN(1.D0)
      TWOTHIRDS  = 2.D0/3.D0
      FOURTHIRDS = 4.D0/3.D0
      FTYP = 'NONE'
!
!-----------------------------------------------------------------------
!
! LOOP OVER THE CULVERTS
!
      DO N=1,NBUSE
!
!       IDENTIFIES ENTRY / EXIT NODES
!
!       NUMBER OF THE POINTS
        I1=ENTBUS(N)
        I2=SORBUS(N)
!
!       LOADS, TAKEN AS FREE SURFACE ELEVATION
!
        IF(I1.GT.0) THEN
          S1=H(I1)+ZF(I1)
          QMAX1=0.9D0*H(I1)*V2DPAR%R(I1)/DT
        ELSE
          S1=0.D0
          QMAX1=0.D0
        ENDIF
        IF(I2.GT.0) THEN
          S2=H(I2)+ZF(I2)
          QMAX2=0.9D0*H(I2)*V2DPAR%R(I2)/DT
        ELSE
          S2=0.D0
          QMAX2=0.D0
        ENDIF
!       CASE WHERE ONE OF THE ENDS IS NOT IN THE SUB-DOMAIN
        IF(NCSIZE.GT.1) THEN
          S1=P_MAX(S1)+P_MIN(S1)
          S2=P_MAX(S2)+P_MIN(S2)
          QMAX1=P_MAX(QMAX1)+P_MIN(QMAX1)
          QMAX2=P_MAX(QMAX2)+P_MIN(QMAX2)
        ENDIF
!
!       COEFFICIENTS FOR COMPUTATION OF PRESSURE LOSS
!
        CE1=CEBUS(N,1) ! HEAD LOSS COEFFICIENT AT ENTRANCE
        CE2=CEBUS(N,2)
        CS1=CSBUS(N,1) ! HEAD LOSS COEFFICIENT AT EXIT
        CS2=CSBUS(N,2)
        RD1=ALTBUS(N,1) ! INVERT LEVEL
        RD2=ALTBUS(N,2)
        LARG=LRGBUS(N) ! CULVERT WIDTH IF NOT CIRCULAR
        HAUT1=HAUBUS(N,1) ! CULVERT HEIGHT = CULVERT DIAMETER IF CIRCULAR
        HAUT2=HAUBUS(N,2)
        RADI1=0.5D0*HAUT1 ! CULVERT RADIUS IF CIRCULAR
        RADI2=0.5D0*HAUT2
        RADI = (RADI1+RADI2)/2 ! MEAN RADIUS
        CIR=CIRC(N) ! CIRCULAR BOOL
        HAUT=MIN(HAUT1,HAUT2) ! MINIMAL HEIGHT OR DIAMETER
        D1=DELBUS(N,1) ! CULVERT ANGLE WITH BOTTOM IN DEGREES
        D2=DELBUS(N,2)
        H1=HAUT1*COS(D1) ! CULVERT HEIGHT IN VERTICAL PLANE
        H2=HAUT2*COS(D2)
!
!       FOR OPT1 ONLY :
        L=LBUS(N) ! LINEAR HEAD LOSS
!
!       FOR OPT2 ONLY :
        FRIC=FRICBUS(N) ! MANNING COEFFICIENT
        LONG=LONGBUS(N) ! CULVERT LENGTH
        TRASH=CTRASH(N) ! TRASH SCREENS HEADLOSSES COEF.
!       TRASH SCREENS ARE NOT TAKEN INTO ACCOUNT IN FLOW TYPE 1 
!       USE CE1 OR CE2 TO TAKE IT INTO ACCOUNT ACCORDING TO THE
!       LOCATION OF THE TRASH SCREEN
        CORR56=C56(N) ! COEF. TO DIFFERENTIATE BTW FTYP 5 AND 6
        VALVE=CV(N) ! HEADLOSSES COEF. FOR VALVE
        CORRV5=CV5(N) ! CORRECT. COEF. APPLIED TO 'VALVE' WITH FTYP 5
        CORR5=C5(N) ! CORRECT. COEF. APPLIED TO 'CE' WITH FTYP 5
!
!       CHECK VARIABLES CONSISTENCIES
        IF(CE1+L+CS2.LT.1D-6) THEN
          WRITE(LU,*) 'BUSE: 1->2 HEADLOSS COEFFICIENTS ARE ZEROS'
          CALL PLANTE(1)
          STOP
        ELSEIF(CE2+L+CS1.LT.1D-6) THEN
          WRITE(LU,*) 'BUSE: 2->1 HEADLOSS COEFFICIENTS ARE ZEROS'
          CALL PLANTE(1)
          STOP
        ELSEIF(HAUT1.LT.1D-6) THEN
          WRITE(LU,*) 'BUSE: INLET CULVERT DIAMETER OR HEIGHT IS ZERO'
          CALL PLANTE(1)
          STOP
        ELSEIF(HAUT2.LT.1D-6) THEN
          WRITE(LU,*) 'BUSE: OUTLET CULVERT DIAMETER OR HEIGHT IS ZERO'
          CALL PLANTE(1)
          STOP
        ENDIF

!       COMPUTES THE FLOW ACCORDING TO DELTAH
!       IF THE LINEAR PRESSURE LOSS IS NEGLIGIBLE, COULD HAVE DIFFERENT
!       ENTRY / EXIT SECTIONS
!
!       === OPTION 1 : CARLIER'S FORMULATION ===
        IF(OPTBUSE.EQ.1) THEN
          FORMULA_NAME = 'CARLIER'
!
          IF(S1.GE.S2) THEN
!
            IF(S1.GT.RD1.AND.S1.GT.RD2) THEN
!
              IF(S1.LT.(RD1+H1).AND.S1.LT.(RD2+H2)) THEN
!             FREE SURFACE FLOW WHICH FOLLOWS A WEIR LAW
                IF(S2.GT.(TWOTHIRDS*(S1-RD1))+RD2) THEN
!                > DOWNSTREAM CONTROL
                  FTYP = 'SUB WEIR 1->2'
                  IF(CIR.GT.0.D0) THEN
                    SECBUS(N) = PI*0.5D0*RADI2*(S2-RD2)
                  ELSE
                    SECBUS(N) = LARG*(S2-RD2)
                  ENDIF
                  Q = SECBUS(N)*SQRT(2.D0*GRAV*(S1-S2)/(CE1+L+CS2))
                ELSE
!                > UPSTREAM CONTROL
                  FTYP = 'UNSUB WEIR 1->2'
                  IF(CIR.GT.0.D0) THEN
                    SECBUS(N) = PI*0.5D0*RADI1*(S1-RD1)
!                   CIRCULAR WEIR FORMULA (CARLIER WITH UPSTREAM CHANNEL
!                   WIDTH SUPPOSED EQUAL TO 2*CULVERT DIAMETER)
                    CD = (0.555D0+HAUT1/(110.D0*(S1-RD1))+0.041D0
     &                                                *((S1-RD1)/HAUT1))
                    K = 3.203D0*((S1-RD1)/HAUT1)**1.975D0-0.842D0
     &                                           *((S1-RD1)/HAUT1)**3.78D0
                    Q = CD*K*HAUT1**(2.5D0)
                  ELSE
                    SECBUS(N) = LARG*(S1-RD1)
!                   RECTANGULAR WEIR FORMULA
                    Q = SECBUS(N)*SQRT(2.D0*GRAV*(S1-RD1))*0.385D0
                  ENDIF

                ENDIF
              ELSE
!               PRESSURE FLOW --> ORIFICE LAW
                IF(CIR.GT.0.D0) THEN
                  SECBUS(N) = PI*RADI1**2
                ELSE
                  SECBUS(N) = LARG*HAUT1
                ENDIF
                IF(S1.GE.(RD1+H1).AND.S2.LT.(RD2+H2)) THEN
!               > PARTIALLY PRESSURIZED FLOW
                  FTYP = 'UNSUB ORIFICE 1->2'
                  IF(S1.GE.(RD2+H2)) THEN
                    Q = SECBUS(N)*SQRT(2.D0*GRAV*(S1-(RD2+H2))
     &                                                 /(1.D0+CE1+L))
                  ELSE ! ONLY POSSIBLE WITH STEEP ADVERSE SLOPE
                    Q = SECBUS(N)*SQRT(2.D0*GRAV*(S1-S2)
     &                                                 /(1.D0+CE1+L))
                  ENDIF
                ELSE 
!               > FULLY PRESSURIZED FLOW
                  FTYP = 'SUB ORIFICE 1->2'
                  Q = SECBUS(N)*SQRT(2.D0*GRAV*(S1-S2)/(L+CS2+CE1))
                ENDIF
              ENDIF
            ELSE
              FTYP = '0'
              Q = 0.D0
            ENDIF
!
          ELSE
!
            IF(S2.GT.RD1.AND.S2.GT.RD2) THEN
              IF(S2.LT.(RD1+H1).AND.S2.LT.(RD2+H2)) THEN
!               FREE SURFACE FLOW WHICH FOLLOWS A WEIR LAW
                IF(S1.GT.(TWOTHIRDS*(S2-RD1)+RD1)) THEN
!                > DOWNSTREAM CONTROL
                  FTYP = 'SUB WEIR 2->1'
                  IF(CIR.GT.0.D0) THEN
                    SECBUS(N) = PI*0.5D0*RADI1*(S1-RD1)
                  ELSE
                    SECBUS(N) = LARG*(S1-RD1)
                  ENDIF
                  Q = -SECBUS(N)*SQRT(2.D0*GRAV*(S2-S1)/(CE2+L+CS1))
                ELSE
!                > UPSTREAM CONTROL
                  FTYP = 'UNSUB WEIR 2->1'
                  IF(CIR.GT.0.D0) THEN
                    SECBUS(N) = PI*0.5D0*RADI1*(S2-RD2)
!                   CIRCULAR WEIR FORMULA (CARLIER WITH UPSTREAM 
!                   CHANNEL WIDTH SUPPOSED EQUAL TO 2*CULVERT DIAMETER)
                    CD = (0.555D0+HAUT2/(110.D0*(S2-RD2))+0.041D0
     &                                             *((S2-RD2)/HAUT2))
                    K = 3.203D0*((S2-RD2)/HAUT2)**1.975D0-0.842D0
     &                                        *((S2-RD2)/HAUT2)**3.78D0
                    Q = CD*K*HAUT2**(2.5D0)
                  ELSE
                    SECBUS(N) = LARG*(S2-RD2)
!                   RECTANGULAR WEIR FORMULA
                    Q = -SECBUS(N)*SQRT(2.D0*GRAV*(S2-RD2))*0.385D0
                  ENDIF
                ENDIF
              ELSE
!               PRESSURE FLOW --> ORIFICE LAW
                IF(CIR.GT.0.D0) THEN
                  SECBUS(N) = PI*RADI1**2
                ELSE
                  SECBUS(N) = LARG*HAUT1
                ENDIF
                IF(S2.GE.(RD2+H2).AND.S1.LT.(RD1+H1)) THEN
!               > PARTIALLY PRESSURIZED FLOW
                  FTYP = 'UNSUB ORIFICE 2->1'
                  IF(S2.GE.(RD1+H1)) THEN
                    Q = -SECBUS(N)*SQRT(2.D0*GRAV*(S2-(RD1+H1))
     &                                                 /(1.D0+CE2+L))
                  ELSE ! ONLY POSSIBLE WITH STEEP ADVERSE SLOPE
                    Q = -SECBUS(N)*SQRT(2.D0*GRAV*(S2-S1)
     &                                                 /(1.D0+CE2+L))
                  ENDIF
                ELSE
!               > FULLY PRESSURIZED FLOW
                  FTYP = 'SUB ORIFICE 2->1'
                  Q = -SECBUS(N)*SQRT(2.D0*GRAV*(S2-S1)/(L+CS1+CE2))
                ENDIF
              ENDIF
            ELSE
              Q=0.D0
            ENDIF
          ENDIF
!
!       === OPTION 2 : BODHAINE'S FORMULATION ===
!       Q IS CALCULATED ACCORDING TO 5 TYPES OF FLOW
!       CALCULATION OF DISCHARGES BASED ON WATER LEVELS S1 AND S2
!       EQUATIONS BASED ON BODHAINE (1968) + CARLIER (1976)
        ELSEIF(OPTBUSE.EQ.2) THEN
          FORMULA_NAME = 'BODHAINE'
          IF(LONG.LT.1D-6) THEN
            WRITE(LU,*) 'BUSE: CULVERT LENGTH IS ZERO'
            CALL PLANTE(1)
            STOP
          ENDIF
!         WL CHANNEL HIGHER THAN WL FCA; ONLY INFLOW POSSIBLE
          IF(S1.GE.S2) THEN
!           IF WL CHANNEL IS GREATER THAN BOTTOM OF CULVERT THEN ...
            IF(S1.GT.RD1.AND.S1.GT.RD2) THEN
!             FREE SURFACE FLOW (FTYP=1,2,3)
              IF((S1-RD1).LT.1.5D0*H1.AND.S2.LE.(RD2+H2)) THEN
!               CRITICAL SLOPE CALCULATION TO DIFFERENTIATE FTYP 1
                IF(CIR.GT.0.D0) THEN
!                 > CIRCULAR CULVERT
!                 CRITICAL HYDRAULIC RADIUS
                  TETA = 2.D0*ACOS((RADI1-TWOTHIRDS*(S1-RD1))/RADI1)
                  PERIM = TETA*RADI1
                  IF(PERIM.LT.1D-6) THEN
                    WRITE(LU,*) 'BUSE: PERIMETER IS ZERO'
                    CALL PLANTE(1)
                    STOP
                  ENDIF
                  RAYON = (0.125D0*(TETA-SIN(TETA))
     &                                        *(2.D0*RADI1)**2)/PERIM
                ELSE
!                 > RECTANGULAR CULVERT
!                 CRITICAL HYDRAULIC RADIUS
                  RAYON = TWOTHIRDS*(S1-RD1)*LARG
     &                                /(2.D0*TWOTHIRDS*(S1-RD1)+LARG)
                ENDIF
                IF(RAYON.LT.1D-6) THEN
                  WRITE(LU,*) 'BUSE: HYDRAULIC RADIUS IS ZERO'
                  CALL PLANTE(1)
                  STOP
                ENDIF
                SCRIT = GRAV*(TWOTHIRDS*(S1-RD1))*FRIC**2
     &                                 /(RAYON**(FOURTHIRDS))
                SLOPE = (RD1-RD2)/LONG
                IF(SLOPE.GE.SCRIT)THEN 
!               CRITICAL DEPTH AT INLET - FLOW TYPE 1 
                  FTYP='CRT DPTH AT INL 1'
                  IF(CIR.GT.0.D0) THEN
!                   > CIRCULAR CULVERT
!                   SECTION AT CULVERT INLET (CRITICAL DEPTH)
                    SECBUS(N) = 0.125D0*(TETA-SIN(TETA))
     &                                               *(2.D0*RADI1)**2
                  ELSE
!                   > RECTANGULAR CULVERT
!                   SECTION AT CULVERT INLET (CRITICAL DEPTH)
                    SECBUS(N) = LARG*(TWOTHIRDS*(S1-RD1))
                  ENDIF
!                 ONLY INLET HEADLOSSES
                  IF(CE1.LT.1D-6) THEN
                    WRITE(LU,*) 'BUSE: INLET HEAD LOSS COEFFICIENT'
                    WRITE(LU,*) ' IS ZERO'
                    CALL PLANTE(1)
                    STOP
                  ENDIF
!                 Q = SECBUS(N)
!    &               *SQRT(2.D0*GRAV*(S1-(RD1+TWOTHIRDS*(S1-RD1)))/CE1)
!                 simplified into:
                  Q = SECBUS(N)
     &               *SQRT(TWOTHIRDS*GRAV*(S1-RD1)/CE1)
                ELSE
!                 SUBMERGED WEIR - FLOW TYPE 3
                  IF(S2.GT.(TWOTHIRDS*(S1-RD1)+RD2)) THEN
                    FTYP=' SUB WEIR 3'
!                   MEAN WATER DEPTH FOR HEADLOSSES CALCULATION
                    HAST = 0.5D0*(S1-RD1)+0.5D0*(S2-RD2)
                    IF(CIR.GT.0.D0) THEN
!                     > CIRCULAR CULVERT
!                     SECTION AT CULVERT OUTLET
                      TETA = 2.D0*ACOS((RADI2-(S2-RD2))/RADI2)
                      SECBUS(N) = 0.125D0*(TETA-SIN(TETA))
     &                                                *(2.D0*RADI2)**2
!                     MEAN HYDRAULIC RADIUS FOR HEADLOSSES CALCULATION
                      TETAM = 2.D0*ACOS((RADI-HAST)/RADI)
                      PERIM = TETAM*RADI
                      IF(PERIM.LT.1D-6) THEN
                        WRITE(LU,*) 'BUSE: PERIMETER IS ZERO'
                        CALL PLANTE(1)
                        STOP
                      ENDIF
                      RAYON = (0.125D0*(TETAM-SIN(TETAM))
     &                                          *(2.D0*RADI)**2)/PERIM
                    ELSE
!                     > RECTANGULAR CULVERT
!                     SECTION AT CULVERT OUTLET
                      SECBUS(N) = LARG*(S2-RD2)
                      IF(2.D0*HAST+LARG.LT.1D-6) THEN
                        WRITE(LU,*) 'BUSE: NO WIDTH NOR MEAN WATER',
     &                   ' DEPTH'
                        CALL PLANTE(1)
                        STOP
                      ENDIF
!                     MEAN HYDRAULIC RADIUS FOR HEADLOSSES CALCULATION
                      RAYON = HAST*LARG/(2.D0*HAST+LARG)
                    ENDIF
                    IF(RAYON.LT.1D-6) THEN
                      WRITE(LU,*) 'BUSE: WIDTH OR MEAN WATER DEPTH ',
     &                  'IS ZERO'
                      CALL PLANTE(1)
                      STOP
                    ENDIF
!                   LINEAR HEADLOSSES
                    L = 2.D0*GRAV*LONG*FRIC**2/RAYON**FOURTHIRDS
                    Q=SECBUS(N)*SQRT(2.D0*GRAV*(S1-S2)
     &                                      /(CE1+L+CS2+VALVE+TRASH))
!
!                 UNSUBMERGED WEIR - FLOW TYPE 2
!                 WE SUPPOSE CRITICAL DEPTH EQUAL TO 2/3 UPSTREAM
!                 WATER DEPTH AT CULVERT OUTLET
                  ELSE
                    FTYP='CRT DPTH AT OUT 2'
!                   MEAN WATER DEPTH FOR HEADLOSSES CALCULATION
!                   HAST = 0.5D0*TWOTHIRDS*(S1-RD1)+0.5D0*(S1-RD1)
!                   simplified into:
                    HAST = (5.D0/6.D0)*(S1-RD1)
                    IF(CIR.GT.0.D0) THEN
!                     > CIRCULAR CULVERT
!                     SECTION AT CULVERT OUTLET (CRITICAL DEPTH)
                      TETA = 2.D0*ACOS((RADI2-(TWOTHIRDS
     &                                               *(S1-RD1)))/RADI2)
                      SECBUS(N) = 0.125D0*(TETA-SIN(TETA))
     &                                                *(2.D0*RADI2)**2
!                     MEAN HYDRAULIC RADIUS FOR HEADLOSSES CALCULATION
                      TETAM = 2.D0*ACOS((RADI-HAST)/RADI)
                      PERIM = TETAM*RADI
                      IF(PERIM.LT.1D-6) THEN
                        WRITE(LU,*) 'BUSE: PERIMETER IS ZERO'
                        CALL PLANTE(1)
                        STOP
                      ENDIF
                      RAYON = (0.125D0*(TETAM-SIN(TETAM))
     &                                         *(2.D0*RADI)**2)/PERIM
                    ELSE
!                     > RECTANGULAR CULVERT
!                     SECTION AT CULVERT OUTLET (CRITICAL DEPTH)
                      SECBUS(N) = LARG*(TWOTHIRDS*(S1-RD1))
                      IF(2.D0*HAST+LARG.LT.1D-6) THEN
                        WRITE(LU,*) 'BUSE: NO WIDTH NOR MEAN WATER',
     &                   ' DEPTH'
                        CALL PLANTE(1)
                        STOP
                      ENDIF
!                     MEAN HYDRAULIC RADIUS FOR HEADLOSSES CALCULATION
                      RAYON = HAST*LARG/(2.D0*HAST+LARG)
                    ENDIF
                    IF(RAYON.LT.1D-6) THEN
                      WRITE(LU,*) 'BUSE: WIDTH OR MEAN WATER DEPTH ',
     &                  'IS ZERO'
                      CALL PLANTE(1)
                      STOP
                    ENDIF
!                   LINEAR HEADLOSSES
                    L = 2.D0*GRAV*LONG*FRIC**2/RAYON**FOURTHIRDS
                    IF(S1.GE.(RD2+TWOTHIRDS*(S1-RD1)))THEN
                      Q = SECBUS(N)
     &                   *SQRT(2.D0*GRAV*(S1-(RD2+TWOTHIRDS*(S1-RD1)))
     &                                       /(CE1+L+VALVE+CS2+TRASH))
                    ELSE ! ONLY POSSIBLE WITH STEEP ADVERSE SLOPE
                      Q = SECBUS(N)
     &                   *SQRT(2.D0*GRAV*(S1-S2)
     &                                       /(CE1+L+VALVE+CS2+TRASH))
                    ENDIF
                  ENDIF
                ENDIF
!
!             PRESSURE FLOW --> ORIFICE LAW (FTYP: 5,6)
              ELSEIF(((S1-RD1).GE.1.5D0*H1).AND.((S2-RD2).LE.H2)) THEN
!               MEAN WATER DEPTH RADIUS FOR HEADLOSSES CALCULATION
                HAST = HAUT1
                IF(CIR.GT.0.D0) THEN
!                 > CIRCULAR CULVERT
!                 WHOLE SECTION
                  SECBUS(N) = PI*RADI1**2
                  RAYON = RADI1/2.D0
                ELSE
!                 > RECTANGULAR CULVERT
                  SECBUS(N) = LARG*HAUT1
                  IF(2.D0*HAST+LARG.LT.1D-6) THEN
                    WRITE(LU,*) 'BUSE: NO WIDTH NOR MEAN WATER',
     &                   ' DEPTH'
                    CALL PLANTE(1)
                    STOP
                  ENDIF
!                 MEAN HYDRAULIC RADIUS FOR HEADLOSSES CALCULATION
                  RAYON = HAST*LARG/(2.D0*HAST+2.D0*LARG)
                ENDIF
                IF(RAYON.LT.1D-6) THEN
                  WRITE(LU,*) 'BUSE: WIDTH OR MEAN WATER DEPTH ',
     &                  'IS ZERO'
                  CALL PLANTE(1)
                  STOP
                ENDIF
!               LINEAR HEADLOSSES
                L = 2.D0*GRAV*LONG*FRIC**2/RAYON**FOURTHIRDS

!               FLOW TYPE 6
                IF(LONG.GE.CORR56*HAUT1) THEN
                  FTYP='ORIFICE 6'
                  IF(S1.GT.(RD2+HAUT)) THEN
                    Q = SECBUS(N)*SQRT(2.D0*GRAV*(S1-(RD2+HAUT))
     &                                      /(CE1+L+VALVE+CS2+TRASH))
                  ELSE ! ONLY POSSIBLE WITH STEEP ADVERSE SLOPE 
                    Q = SECBUS(N)
     &               *SQRT(2.D0*GRAV*(S1-S2)/(CE1+L+VALVE+CS2+TRASH))
                  ENDIF
!               FLOW TYPE 5
                ELSEIF(LONG.LT.CORR56*HAUT1) THEN
                  FTYP='ORIFICE 5'
                  Q=SECBUS(N)*SQRT(2.D0*GRAV*(S1-RD1)
     &                               /(CORR5*CE1+CORRV5*VALVE+TRASH))
                ENDIF
!
!             FLOW TYPE 4 SUBMERGED OUTLET
!              ELSEIF(((S1-RD1).GT.H1).AND.((S2-RD2).GT.H2)) THEN
!             HYPOTHESIS : IF RD2+H2<S2<S1<RD1+H1 FTYP 4 IS ALSO VALID
              ELSEIF((S2-RD2).GT.H2) THEN
                FTYP='SUB OUT 4'
!               CULVERT SECTION TAKEN AT INLET               
!               MEAN WATER DEPTH RADIUS FOR HEADLOSSES CALCULATION
                HAST = HAUT1
                IF(CIR.GT.0.D0) THEN
!                 > CIRCULAR CULVERT
!                 WHOLE SECTION
                  SECBUS(N) = PI*RADI1**2
                  RAYON = RADI1/2.D0
                ELSE
!                 > RECTANGULAR CULVERT
                  SECBUS(N) = LARG*HAUT1
                  IF(2.D0*HAST+LARG.LT.1D-6) THEN
                    WRITE(LU,*) 'BUSE: NO WIDTH NOR MEAN WATER',
     &                   ' DEPTH'
                    CALL PLANTE(1)
                    STOP
                  ENDIF
!                 MEAN HYDRAULIC RADIUS FOR HEADLOSSES CALCULATION
                  RAYON = HAST*LARG/(2.D0*HAST+2.D0*LARG)
                ENDIF
                IF(RAYON.LT.1D-6) THEN
                  WRITE(LU,*) 'BUSE: WIDTH OR MEAN WATER DEPTH ',
     &                  'IS ZERO'
                  CALL PLANTE(1)
                  STOP
                ENDIF
!               LINEAR HEADLOSSES
                L = 2.D0*GRAV*LONG*FRIC**2/RAYON**FOURTHIRDS
                Q = SECBUS(N)*SQRT(2.D0*GRAV*(S1-S2)
     &                                      /(CE1+L+VALVE+CS2+TRASH))
              ENDIF
!           IF WL ON BOTH SIDES IS LOWER THAN THE CULVERT
            ELSE
              FTYP='0'
              Q=0.D0
            ENDIF
!
!         IF S1 IS SMALLER THAN S2; SO ONLY OUTLET FLOW
          ELSE
            IF(S2.GT.RD2.AND.S2.GT.RD1) THEN
!             FREE SURFACE FLOW (FTYP=1,2,3)
              IF(((S2-RD2).LT.1.5D0*H2).AND.((S1-RD1).LE.H1)) THEN
!               CRITICAL SLOPE CALCULATION TO DIFFERENTIATE FTYP 1
                IF(CIR.GT.0.D0) THEN
!                 > CIRCULAR CULVERT
!                 CRITICAL HYDRAULIC RADIUS
                  TETA = 2.D0*ACOS((RADI2-TWOTHIRDS*(S2-RD2))/RADI2)
                  PERIM = TETA*RADI2
                  IF(PERIM.LT.1D-6) THEN
                    WRITE(LU,*) 'BUSE: PERIMETER IS ZERO'
                    CALL PLANTE(1)
                    STOP
                  ENDIF
                  RAYON = (0.125D0*(TETA-SIN(TETA))
     &                                           *(2*RADI2)**2)/PERIM
                ELSE
!                 > RECTANGULAR CULVERT
!                 CRITICAL HYDRAULIC RADIUS
                  RAYON = TWOTHIRDS*(S2-RD2)*LARG
     &                                /(2.D0*TWOTHIRDS*(S2-RD2)+LARG)
                ENDIF
                IF(RAYON.LT.1D-6) THEN
                  WRITE(LU,*) 'BUSE: HYDRAULIC RADIUS IS ZERO'
                  CALL PLANTE(1)
                  STOP
                ENDIF
                SCRIT = GRAV*(TWOTHIRDS*(S2-RD2))*FRIC**2
     &                                 /(RAYON**(FOURTHIRDS))
                SLOPE = (RD2-RD1)/LONG
                IF(SLOPE.GE.SCRIT)THEN 
!               CRITICAL DEPTH AT INLET - FLOW TYPE 1 
                  FTYP='CRT DPTH AT INL -1'
                  IF(CIR.GT.0.D0) THEN
!                   > CIRCULAR CULVERT
!                   SECTION AT CULVERT INLET (CRITICAL DEPTH)
                    SECBUS(N) = 0.125D0*(TETA-SIN(TETA))
     &                                               *(2.D0*RADI2)**2
                  ELSE
!                   > RECTANGULAR CULVERT
!                   SECTION AT CULVERT INLET (CRITICAL DEPTH)
                    SECBUS(N) = LARG*(TWOTHIRDS*(S2-RD2))
                  ENDIF
!                 ONLY INLET HEADLOSSES
                  IF(CE2.LT.1D-6) THEN
                    WRITE(LU,*) 'BUSE: INLET HEAD LOSS COEFFICIENT'
                    WRITE(LU,*) ' IS ZERO'
                    CALL PLANTE(1)
                    STOP
                  ENDIF
!                 Q = SECBUS(N)
!     &              *SQRT(2.D0*GRAV*(S2-(RD2+TWOTHIRDS*(S2-RD2)))/CE2)
!                 simplified into:
                  Q = SECBUS(N)
     &               *SQRT(TWOTHIRDS*GRAV*(S2-RD2)/CE2)
                ELSE
!                 SUBMERGED WEIR - FLOW TYPE 3
                  IF(S1.GT.(TWOTHIRDS*(S2-RD2)+RD1)) THEN
                    FTYP='SUB WEIR -3'
!                   MEAN WATER DEPTH FOR HEADLOSSES CALCULATION
                    HAST = 0.5D0*(S2-RD2)+0.5D0*(S1-RD1)
                    IF(CIR.GT.0.D0) THEN
!                     > CIRCULAR CULVERT
!                     SECTION AT CULVERT OUTLET
                      TETA = 2.D0*ACOS((RADI1-(S1-RD1))/RADI1)
                      SECBUS(N) = 0.125D0*(TETA-SIN(TETA))
     &                                               *(2.D0*RADI1)**2
!                     MEAN HYDRAULIC RADIUS FOR HEADLOSSES CALCULATION
                      TETAM = 2.D0*ACOS((RADI-HAST)/RADI)
                      PERIM = TETAM*RADI
                      IF(PERIM.LT.1D-6) THEN
                        WRITE(LU,*) 'BUSE: PERIMETER IS ZERO'
                        CALL PLANTE(1)
                        STOP
                      ENDIF
                      RAYON = (0.125D0*(TETAM-SIN(TETAM))
     &                                         *(2.D0*RADI)**2)/PERIM
                    ELSE
!                     > RECTANGULAR CULVERT
!                     SECTION AT CULVERT OUTLET
                      SECBUS(N) = LARG*(S1-RD1)
                      IF(2.D0*HAST+LARG.LT.1D-6) THEN
                        WRITE(LU,*) 'BUSE: NO WIDTH NOR MEAN WATER',
     &                   ' DEPTH'
                        CALL PLANTE(1)
                        STOP
                      ENDIF
!                     MEAN HYDRAULIC RADIUS FOR HEADLOSSES CALCULATION
                      RAYON = HAST*LARG/(2.D0*HAST+LARG)
                    ENDIF
                    IF(RAYON.LT.1D-6) THEN
                      WRITE(LU,*) 'BUSE: WIDTH OR MEAN WATER DEPTH ',
     &                  'IS ZERO'
                      CALL PLANTE(1)
                      STOP
                    ENDIF
!                   LINEAR HEADLOSSES
                    L = 2.D0*GRAV*LONG*FRIC**2/RAYON**FOURTHIRDS
                    Q = -SECBUS(N)*SQRT(2.D0*GRAV*(S2-S1)
     &                                       /(CE2+L+VALVE+CS1+TRASH))
!
!                 UNSUBMERGED WEIR - FLOW TYPE 2
!                 WE SUPPOSE CRITICAL DEPTH EQUAL TO 2/3 UPSTREAM
!                 WATER DEPTH AT CULVERT OUTLET
                  ELSE
                    FTYP='CRT DPTH AT OUT -2'
!                   MEAN WATER DEPTH FOR HEADLOSSES CALCULATION
!                   HAST = 0.5D0*TWOTHIRDS*(S2-RD2)+0.5D0*(S2-RD2)
!                   simplified into:
                    HAST = (5.D0/6.D0)*(S2-RD2)
                    IF(CIR.GT.0.D0) THEN
!                     > CIRCULAR CULVERT
!                     SECTION AT CULVERT OUTLET (CRITICAL DEPTH)
                      TETA = 2.D0*ACOS((RADI1-(TWOTHIRDS
     &                                              *(S2-RD2)))/RADI1)
                      SECBUS(N) = 0.125D0*(TETA-SIN(TETA))
     &                                               *(2.D0*RADI1)**2
!                     MEAN HYDRAULIC RADIUS FOR HEADLOSSES CALCULATION
                      TETAM = 2*ACOS((RADI-HAST)/RADI)
                      PERIM = TETAM*RADI
                      IF(PERIM.LT.1D-6) THEN
                        WRITE(LU,*) 'BUSE: PERIMETER IS ZERO'
                        CALL PLANTE(1)
                        STOP
                      ENDIF
                      RAYON = (0.125D0*(TETAM-SIN(TETAM))
     &                                         *(2.D0*RADI)**2)/PERIM
                    ELSE
!                     > RECTANGULAR CULVERT
!                     SECTION AT CULVERT OUTLET (CRITICAL DEPTH)
                      SECBUS(N) = LARG*(TWOTHIRDS*(S2-RD2))
                      IF(2.D0*HAST+LARG.LT.1D-6) THEN
                        WRITE(LU,*) 'BUSE: NO WIDTH NOR MEAN WATER',
     &                   ' DEPTH'
                        CALL PLANTE(1)
                        STOP
                      ENDIF
!                     MEAN HYDRAULIC RADIUS FOR HEADLOSSES CALCULATION
                      RAYON = HAST*LARG/(2.D0*HAST+LARG)
                    ENDIF
                    IF(RAYON.LT.1D-6) THEN
                      WRITE(LU,*) 'BUSE: WIDTH OR MEAN WATER DEPTH ',
     &                  'IS ZERO'
                      CALL PLANTE(1)
                      STOP
                    ENDIF
!                   LINEAR HEADLOSSES
                    L = 2.D0*GRAV*LONG*FRIC**2/RAYON**FOURTHIRDS
                    IF(S2.GE.(RD1+TWOTHIRDS*(S2-RD2)))THEN
                      Q = -SECBUS(N)
     &                    *SQRT(2.D0*GRAV*(S2-(RD1+TWOTHIRDS*(S2-RD2)))
     &                                        /(CE2+VALVE+L+CS1+TRASH))
                    ELSE ! ONLY POSSIBLE WITH STEEP ADVERSE SLOPE
                      Q = -SECBUS(N)
     &                    *SQRT(2.D0*GRAV*(S2-S1)
     &                                        /(CE2+VALVE+L+CS1+TRASH))
                    ENDIF
                  ENDIF
                ENDIF
!             PRESSURE FLOW --> ORIFICE LAW (FTYP: 5,6)
              ELSEIF(((S2-RD2).GE.1.5D0*H2).AND.((S1-RD1).LE.H1)) THEN
!               MEAN WATER DEPTH RADIUS FOR HEADLOSSES CALCULATION
                HAST = HAUT2
                IF(CIR.GT.0.D0) THEN
!                 > CIRCULAR CULVERT
!                 WHOLE SECTION
                  SECBUS(N) = PI*RADI2**2
                  RAYON = RADI2/2.D0
                ELSE
!                 > RECTANGULAR CULVERT
                  SECBUS(N) = LARG*HAUT2
                  IF(2.D0*HAST+LARG.LT.1D-6) THEN
                    WRITE(LU,*) 'BUSE: NO WIDTH NOR MEAN WATER',
     &                   ' DEPTH'
                    CALL PLANTE(1)
                    STOP
                  ENDIF
!                 MEAN HYDRAULIC RADIUS FOR HEADLOSSES CALCULATION
                  RAYON = HAST*LARG/(2.D0*HAST+2.D0*LARG)
                ENDIF
                IF(RAYON.LT.1D-6) THEN
                  WRITE(LU,*) 'BUSE: WIDTH OR MEAN WATER DEPTH ',
     &                  'IS ZERO'
                  CALL PLANTE(1)
                  STOP
                ENDIF
!               LINEAR HEADLOSSES
                L = 2.D0*GRAV*LONG*FRIC**2/RAYON**FOURTHIRDS

!               FLOW TYPE 6
                IF(LONG.GE.CORR56*HAUT2) THEN
                  FTYP='ORIFICE -6'
                  IF(S2.GT.(RD1+HAUT)) THEN
                    Q = -SECBUS(N)*SQRT(2.D0*GRAV*(S2-(RD1+HAUT))
     &                                      /(CE2+VALVE+L+CS1+TRASH))
                  ELSE ! ONLY POSSIBLE WITH STEEP ADVERSE SLOPE
                    Q = -SECBUS(N)*SQRT(2.D0*GRAV*(S2-S1)
     &                                      /(CE2+VALVE+L+CS1+TRASH))
                  ENDIF
!               FLOW TYPE 5
                ELSEIF(LONG.LT.CORR56*HAUT2) THEN
                  FTYP='ORIFICE -5'
                  Q = -SECBUS(N)*SQRT(2.D0*GRAV*(S2-RD2)
     &                               /(CORR5*CE2+CORRV5*VALVE+TRASH))
                ENDIF
!             FLOW TYPE 4 SUBMERGED OUTLET
!              ELSEIF(S2.GT.(RD2+H2).AND.S1.GT.(RD1+H1)) THEN
!             HYPOTHESIS : IF RD1+H1<S1<S2<RD2+H2 FTYP 4 IS ALSO VALID
              ELSEIF((S1-RD1).GT.H1) THEN
                FTYP='SUB OUT -4'
!               MEAN WATER DEPTH RADIUS FOR HEADLOSSES CALCULATION
                HAST = HAUT2
                IF(CIR.GT.0.D0) THEN
!                 > CIRCULAR CULVERT
!                 WHOLE SECTION
                  SECBUS(N) = PI*RADI2**2
                  RAYON = RADI2/2.D0
                ELSE
!                 > RECTANGULAR CULVERT
                  SECBUS(N) = LARG*HAUT2
                  IF(2.D0*HAST+LARG.LT.1D-6) THEN
                    WRITE(LU,*) 'BUSE: NO WIDTH NOR MEAN WATER',
     &                   ' DEPTH'
                    CALL PLANTE(1)
                    STOP
                  ENDIF
!                 MEAN HYDRAULIC RADIUS FOR HEADLOSSES CALCULATION
                  RAYON = HAST*LARG/(2.D0*HAST+2.D0*LARG)
                ENDIF
                IF(RAYON.LT.1D-6) THEN
                  WRITE(LU,*) 'BUSE: WIDTH OR MEAN WATER DEPTH ',
     &                  'IS ZERO'
                  CALL PLANTE(1)
                  STOP
                ENDIF
!               LINEAR HEADLOSSES
                L = 2.D0*GRAV*LONG*FRIC**2/RAYON**FOURTHIRDS
                Q = -SECBUS(N)
     &               *SQRT(2.D0*GRAV*(S2-S1)/(CE2+VALVE+L+CS1+TRASH))
              ENDIF
!           IF WL ON BOTH SIDES IS LOWER THAN THE CULVERT
            ELSE
              FTYP='0'
              Q=0.D0
            ENDIF
          ENDIF
!       WRONG CHOICE OF OPTBUSE VALUE
        ELSE
          WRITE(LU,*) 'WRONG CHOICE OF OPTBUSE VALUE'
          CALL PLANTE(1)
          STOP
        ENDIF
!
!       NOTHING HAPPENS IF THE LOADS AT THE 2 ENDS ARE LOWER THAN
!       THE ELEVATION OF THE NOZZLES
!
        IF(S1.LT.RD1.AND.S2.LT.RD2) Q=0.D0
        IF(HAUT1.EQ.0.D0.OR.HAUT2.EQ.0.D0) Q=0.D0
!
!       FILLS OUT DBUS(N) USING RELAXATION
!
        DBUS(N)= RELAXB*Q + (1.D0-RELAXB)*DBUS(N)
!
!       LIMITATION WITH AVAILABLE WATER
!
        IF(DBUS(N).GT.0.D0) THEN
          DBUS(N)=MIN(QMAX1,DBUS(N))
        ELSE
          DBUS(N)=MAX(-QMAX2,DBUS(N))
        ENDIF
!
!       SLUICE VALVE TREATMENT
!
        IF((CLPBUS(N).EQ.1.AND.S2.GT.S1).OR.
     &     (CLPBUS(N).EQ.2.AND.S1.GT.S2).OR.
     &     (CLPBUS(N).EQ.3))
     &     DBUS(N) = 0.D0
!
!       PRINT FLOW RATES VALUES FOR EACH ACTIVE CULVERT
        IF(ENTET.AND.ABS(DBUS(N)).GT.1.D-4) THEN
          WRITE(LU,  "(A,I4,A,F23.16,A,A,A)") 
     &     'CULVERT ',N,' DISCHARGE OF ',DBUS(N),
     &                                ' M3/S (FTYP=', TRIM(FTYP), ')'
        ENDIF
!
!  TREATS THE VELOCITIES AT THE SOURCES
!  SAME APPROACH FOR VELOCITY AND TRACER
!
        IF(DBUS(N).GT.0.D0) THEN
          UBUS(2,N) = (COS(D2)*DBUS(N)/SECBUS(N)) * COS(ANGBUS(N,2))
          VBUS(2,N) = (COS(D2)*DBUS(N)/SECBUS(N)) * SIN(ANGBUS(N,2))
          IF(I1.GT.0) THEN
            IF (PRESENT(KSCE)) THEN
              VOFFSET = (KSCE(NPTSCE+N)-1)*NPOIN2
            ELSE
              VOFFSET = 0
            ENDIF
            UBUS(1,N) = U(I1+VOFFSET)
            VBUS(1,N) = V(I1+VOFFSET)
          ELSE
            UBUS(1,N) = 0.D0
            VBUS(1,N) = 0.D0
          ENDIF
          IF(NCSIZE.GT.1) THEN
            UBUS(1,N) = P_MAX(UBUS(1,N))+P_MIN(UBUS(1,N))
            VBUS(1,N) = P_MAX(VBUS(1,N))+P_MIN(VBUS(1,N))
          ENDIF
        ELSEIF(DBUS(N).LT.0.D0) THEN
          UBUS(1,N) = (COS(D1)*DBUS(N)/SECBUS(N)) * COS(ANGBUS(N,1))
          VBUS(1,N) = (COS(D1)*DBUS(N)/SECBUS(N)) * SIN(ANGBUS(N,1))
          IF(I2.GT.0) THEN
            IF (PRESENT(KSCE)) THEN
              VOFFSET = (KSCE(NPTSCE+NBUSE+N)-1)*NPOIN2
            ELSE
              VOFFSET = 0
            ENDIF
            UBUS(2,N) = U(I2+VOFFSET)
            VBUS(2,N) = V(I2+VOFFSET)
          ELSE
            UBUS(2,N) = 0.D0
            VBUS(2,N) = 0.D0
          ENDIF
          IF(NCSIZE.GT.1) THEN
            UBUS(2,N) = P_MAX(UBUS(2,N))+P_MIN(UBUS(2,N))
            VBUS(2,N) = P_MAX(VBUS(2,N))+P_MIN(VBUS(2,N))
          ENDIF
        ELSEIF(DBUS(N).EQ.0.D0) THEN
          UBUS(1,N) = 0.D0
          VBUS(1,N) = 0.D0
          UBUS(2,N) = 0.D0
          VBUS(2,N) = 0.D0
          IF(NCSIZE.GT.1) THEN
            UBUS(1,N) = P_MAX(UBUS(1,N))+P_MIN(UBUS(1,N))
            VBUS(1,N) = P_MAX(VBUS(1,N))+P_MIN(VBUS(1,N))
            UBUS(2,N) = P_MAX(UBUS(2,N))+P_MIN(UBUS(2,N))
            VBUS(2,N) = P_MAX(VBUS(2,N))+P_MIN(VBUS(2,N))
          ENDIF
        ENDIF
!
!       TREATS THE TRACER :
!       NOTA : NBUSE + N <==> N,2
!                      N <==> N,1
!
        IF(NTRAC.GT.0) THEN
          DO ITRAC=1,NTRAC
            IF(DBUS(N).GE.0.D0) THEN ! I1 --> I2
!             CASE DBUS(N)=0.D0 NOT CLEAR, BUT A VALUE HAS TO BE
!             GIVEN HERE, LEST IT IS USED AFTER
              IF(I1.GT.0) THEN
                IF (PRESENT(KSCE)) THEN
                  VOFFSET = (KSCE(NPTSCE+N)-1)*NPOIN2
                ELSE
                  VOFFSET = 0
                ENDIF
                TBUS%ADR(ITRAC)%P%R(NBUSE+N) = T%ADR(ITRAC)%P%R(I1
     &                                       + VOFFSET)
                TBUS%ADR(ITRAC)%P%R(N)       = T%ADR(ITRAC)%P%R(I1
     &                                       + VOFFSET)
              ELSE
                TBUS%ADR(ITRAC)%P%R(NBUSE+N) = 0.D0
                TBUS%ADR(ITRAC)%P%R(N)       = 0.D0
              ENDIF
            ELSE ! I2 --> I1
              IF(I2.GT.0) THEN
                IF (PRESENT(KSCE)) THEN
                  VOFFSET = (KSCE(NPTSCE+NBUSE+N)-1)*NPOIN2
                ELSE
                  VOFFSET = 0
                ENDIF
                TBUS%ADR(ITRAC)%P%R(N)       = T%ADR(ITRAC)%P%R(I2
     &                                       + VOFFSET)
                TBUS%ADR(ITRAC)%P%R(NBUSE+N) = T%ADR(ITRAC)%P%R(I2
     &                                       + VOFFSET)
              ELSE
                TBUS%ADR(ITRAC)%P%R(N)       = 0.D0
                TBUS%ADR(ITRAC)%P%R(NBUSE+N) = 0.D0
              ENDIF
            ENDIF
            IF(NCSIZE.GT.1) THEN
              TBUS%ADR(ITRAC)%P%R(NBUSE+N)=
     &          P_MAX(TBUS%ADR(ITRAC)%P%R(NBUSE+N))
     &         +P_MIN(TBUS%ADR(ITRAC)%P%R(NBUSE+N))
              TBUS%ADR(ITRAC)%P%R(N)      =
     &          P_MAX(TBUS%ADR(ITRAC)%P%R(N))
     &         +P_MIN(TBUS%ADR(ITRAC)%P%R(N))
            ENDIF
          ENDDO
        ENDIF
!
!  END OF THE LOOP OVER THE CULVERTS
!
      ENDDO ! N
!
!-----------------------------------------------------------------------
!
      RETURN
      END
