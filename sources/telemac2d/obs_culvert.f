!                         ******************
                          MODULE OBS_CULVERT
!                         ******************
!
!***********************************************************************
! BIEF   V9P1
!***********************************************************************
!
!brief    Module containing all subroutines to deal with obstacles
!+        defined as culverts, or passive pipes through which fluxes
!+        are computed or controlled.
!
!history  S.E. BOURBAN (EDF R&D)
!+        01/02/2021
!+        V9P1
!+        Initial implementation.
!+        This work is inspired from work done at HRW by M.S. TURNBULL
!+        together with S.E. BOURBAN
!
!history  S.E. BOURBAN (EDF R&D), L. MESQUITA AND M. SECHER (EDF HYDRO)
!+        01/02/2023
!+        V9P1
!+        Corrected implementation of the hydraulic laws.
!+        This work is inspired from the orginal subroutine BUSE,
!+        developped over the years by C. COULET (ARTELIA),
!+        U.H.MERKEL (MERKEL BURO), A. LEROY (EDF R&D),
!+        J,RIEHME (ADJOINTWARE) and T. VIARD (EDF R&D).
!
!history  S.E.BOURBAN (EDF R&D)
!+        13/07/2024
!+        V9P1
!+        Allowing for pond-to-pond connectivity
!
!history  S.E. BOURBAN (EDF R&D)
!+        13/07/2024
!+        V9P1
!+        Correction to GET_WEI_TRACRATE to work with mates.
!
!history  S.E. BOURBAN (EDF R&D)
!+        13/07/2024
!+        V9P1
!+        Extending the use of obstacles from 2D to 3D.
!
!history  S.E. BOURBAN (EDF R&D), M.S. TURNBULL (HRW)
!+        20/06/2025
!+        V9P1
!+        Correction to the balance of tracers in 2D/3D and FE/FV.
!
!details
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
      TYPE OBJ_CULVERT
!
        INTEGER OLAW,SHAPE,VALVE
        DOUBLE PRECISION CWDTH(2),CWDTD(2),LEVELS(2),
     &     CHAUT(2),CLOES(2),CLOSS(2),CFRIC,LONG,CVALV,C56,
     &     CVALV5,CLOES5,CTRASH,FRIC
        CHARACTER(LEN=32) NPOND(2)
!
        INTEGER :: NWORD = 22
        CHARACTER(LEN=32) :: KWORD(22) = (/
     &    'TYPE OF HYDRAULIC LAW           ' ,  !  1: OLAW    (OPTBUSE)
     &    'SECTIONAL SHAPE                 ' ,  !  2: SHAPE
!           0:CIRCULAR ; 1:RECTANGULAR/TRAPEZOIDALE ; 2:
     &    'VALVE OPERATION                 ' ,  !  3: VALVE
!           0:OPEN ; 1: ONE WAY ; -1 : REVERSE WAY ; 2 : CLOSED
     &    'ELEVATION OF EACH OPENING       ' ,  !  4: LEVELS(2)
!    &    '--------------------------------' ,  !   :
     &    'OPENING DIAMETERS               ' ,  !  5: CHAUT(2)
     &    'OPENING HEIGHTS                 ' ,  !  6: CHAUT(2)
     &    'OPENING WIDTHS AT THE BASE      ' ,  !  7: CWDTH(2)
     &    'OPENING WIDTHS AT THE CEILING   ' ,  !  8: CWDTD(2)
     &    'LENGTH OF THE CULVERT           ' ,  !  9: LONG
!    &    '--------------------------------' ,  !   :
     &    'HEAD LOSS COEFFICIENT AS ENTRY  ' ,  ! 10: CLOES(2)
     &    'HEAD LOSS COEFFICIENT AS EXIT   ' ,  ! 11: CLOSS(2)
     &    'LINEAR HEAD LOSS COEFFICIENT    ' ,  ! 12: CFRIC
     &    'HEAD LOSS DUE TO VALVE          ' ,  ! 13: CVALV
     &    'FACTOR FOR FLOW TYPE 5 OR 6     ' ,  ! 14: C56
     &    'CORRECTION FOR CVALV FLOW TYPE 5' ,  ! 15: CVALV5
     &    'CORRECTION FOR CLOES FLOW TYPE 5' ,  ! 16: CLOES5
     &    'HEAD LOSS COEFF TRASH SCREEN    ' ,  ! 17: CTRASH
     &    'MANNING COEFFICIENT FOR WALLS   ' ,  ! 18: FRIC
!    &    '--------------------------------' ,  !   :
     &    'TIME RELAXATION FACTOR          ' ,  ! 19: GEO%ALAX
     &    'NUMBER OF RELAXATION STEPS      ' ,  ! 20: GEO%NLAX
     &    'DISTANCE OF INFLUENCE           ' ,  ! 21: GEO%LINKS%RA,RB
     &    'NAME OF THE PAIRED STORAGE POND ' /) ! 22: NPOND(2)
!
        TYPE(OBJ_OBSTACLE) :: GEO
        TYPE(OBJ_VARIABLES) :: VAR
!
      END TYPE OBJ_CULVERT
!
!=======================================================================
!
!       2) COMMON VARIABLES
!
!     NOTE:
!
!-----------------------------------------------------------------------
!
      INTEGER :: N_CULVERTS = 0
      TYPE(OBJ_CULVERT), ALLOCATABLE, DIMENSION(:) :: OBS_CVT
!
!=======================================================================
!
      CONTAINS
!
!=======================================================================
!
!                        ***************************
        DOUBLE PRECISION FUNCTION GET_CVT_HYDRAULICS
!                        ***************************
     &( AT,LT,GRAV,J,YP1,YP2,SL1,SL2,LD1,LD2 )
!
!***********************************************************************
! BIEF   V9P1
!***********************************************************************
!
!brief    Hydraulics' laws applicable to culverts.
!
!history  S.E. BOURBAN (EDF R&D)
!+        20/06/2023
!+        V9P1
!+        Initial implementation. Empirical formulations to be added.
!
!history  S. SMOLDERS (FLANDERS HYDRAULICS)
!+        22/07/2025
!+        V9P1
!+        hydraulic laws according to Bodhaine (1968) & Carlier (1976) 
!+        (Case 2) working identical to BUSE.f
!
!reference
!+        DISCHARGE LAW FOR
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| AT            |-->| CURRENT TIME IN SECOND
!| LT            |-->| CURRENT TIME ITERATION (FROM 0 AT THE START)
!| GRAV          |-->| GRAVITY
!| J             |-->| OBSTACLE J
!| YP1,YP2       |-->| VARIABLE BOTTOM ELEVATION OF EACH END
!| SL1,SL2       |-->| WATER LEVEL ON EITHER SIDE OF THE OBSTACLE
!| LD1,LD2       |-->| DYNAMIC LOAD ON EITHER SIDE OF THE OBSTACLE
!| FTYP          |-->| (IN CASE 2) FLOW TYPE NUMBER
!| SL1           |-->| WATER SURFACE LEVEL SIDE 1 OF CULVERT
!| SL2           |-->| WATER SURFACE LEVEL SIDE 2 OF CULVERT
!| SLUP          |-->| WATER SURFACE LEVEL UPSTRAM SIDE OF CULVERT (SL1 OR SL2)
!| SLDW          |-->| WATER SURFACE LEVEL DOWNSTRAM SIDE OF CULVERT (SL1 OR SL2)
!| CLVUP         |-->| BOTTOM ELEVATION UPSTRAM SIDE OF CULVERT (YP1 OR YP2)
!| CLVDW         |-->| BOTTOM ELEVATION DOWNSTRAM SIDE OF CULVERT (YP1 OR YP2)
!| CHTUP         |-->| CULVERT DIAMETER/HEIGHT UPSTREAM (CHAUT1 OR CHAUT2)
!| RAYON         |-->| HYDRAULIC RADIUS
!| L             |-->| CALCULATED LINEAR HEAD LOSSES (CASE 2)
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: LT,J
      DOUBLE PRECISION, INTENT(IN) :: AT,GRAV,YP1,YP2,SL1,SL2,LD1,LD2
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER OLAW,I1,I2,SHAPE,VALVE,FTYP
      DOUBLE PRECISION C,Q,SLUP,SLDW,
     &   AREDW,AREUP,CDUP,CFRIC,CHTDW,CHTUP,CLEUP,CLOSS,CLSDW,
     &   CLVDW,CLVUP,CWDHD,CWDHU,CWTHD,CWTHU,DELTA,GAMMA,
     &   HDW,HUP,KUP,PI,TETA,TWOTHIRDS,FOURTHIRDS,PERIM,RAYON,
     &   FRIC,SCRIT,LONG,CVALV,CVALV5,C56,CLOES5,CTRASH,SLOPE,TETAM,
     &   SECT,HAST,L,CLV
!
!-----------------------------------------------------------------------
!
      PI = 4.D0*ATAN(1.D0)
      TWOTHIRDS  = 2.D0/3.D0
      FOURTHIRDS = 4.D0/3.D0
      OLAW = OBS_CVT(J)%OLAW
      SHAPE = OBS_CVT(J)%SHAPE
      VALVE = OBS_CVT(J)%VALVE
      CFRIC = OBS_CVT(J)%CFRIC
      FRIC = OBS_CVT(J)%FRIC
      LONG = OBS_CVT(J)%LONG
      CVALV = OBS_CVT(J)%CVALV
      C56 = OBS_CVT(J)%C56
      CVALV5 = OBS_CVT(J)%CVALV5
      CLOES5 = OBS_CVT(J)%CLOES5
      CTRASH = OBS_CVT(J)%CTRASH
!     _________________________________________________________________
!     CHECK ON THE DIRECTION OF THE FLOW
!
      IF(SL1.GE.SL2) THEN
!       SL1 IS UPSTREAM
        I1 = 1
        I2 = 2
        SLUP = SL1
        SLDW = SL2
!        LDUP = LD1
!        LDDW = LD2
        IF(VALVE.EQ.0.OR.VALVE.EQ.1) THEN
          C = 1.D0
        ELSEIF(VALVE.EQ.-1.OR.VALVE.EQ.2) THEN
          C = 0.D0
        ELSE
          C = 0.D0
          WRITE(LU,*) 'CULVERT ',J,' ERROR: SET VALVE OPERATION',
     &                ' TO 0,1,-1 OR 2'
        ENDIF
        CLVUP = YP1
        CLVDW = YP2
      ELSE
!       SL2 IS UPSTREAM
        I1 = 2
        I2 = 1
        SLUP = SL2
        SLDW = SL1
!        LDUP = LD2
!        LDDW = LD1
        IF(VALVE.EQ.0.OR.VALVE.EQ.-1) THEN
          C = -1.D0
        ELSEIF(VALVE.EQ.1.OR.VALVE.EQ.2) THEN
          C = 0.D0
        ELSE
          C = 0.D0
          WRITE(LU,*) 'CULVERT ',J,' ERROR: SET VALVE OPERATION',
     &                'TO 0,1,-1 OR 2'
        ENDIF
        CLVUP = YP2
        CLVDW = YP1
      ENDIF
!
!     DEFAULT
      FTYP = 0
      Q = 0.D0
!
!     _________________________________________________________________
!     COMPUTE DEPTH DEPENDANT HEIGHTS (AND PROJECTIONS ?)
!
!     &    '--------------------------------' ,  !   :
!     &    'BOTTOM ELEVATION OF EACH OPENING' ,  !  2: LEVELS(2)
!     &    'HEIGTH OF EACH GATE OPENING     ' ,  !  2: GLEVL(2)
!
      CLVUP = CLVUP + OBS_CVT(J)%LEVELS(I1)
      CLVDW = CLVDW + OBS_CVT(J)%LEVELS(I2)
!      GLVUP = OBS_CVT(J)%GLEVL(I1)
!      GLVDW = OBS_CVT(J)%GLEVL(I2)
!
!     H ALWAYS POSITIVE
      SLUP = MAX( SLUP,CLVUP )
      SLDW = MAX( SLDW,CLVDW )
      HUP = SLUP-CLVUP
      HDW = SLDW-CLVDW
      CLV=0.5D0*(CLVUP+CLVDW)
!
!     _________________________________________________________________
!     COMPUTE WETTED SECTION AREA
!
!     &    '--------------------------------' ,  !   :
!     &    'OPENING DIAMETER                ' ,  !  6: CHAUT(2)
!     &    'OPENING HEIGTH                  ' ,  !  6: CHAUT(2)
!     &    'OPENING WIDTH AT THE BASE       ' ,  !  6: CWDTH(2)
!     &    'OPENING WIDTH AT THE CEILING    ' ,  !  6: CWDTD(2)
!     &    'SHAPE OF THE OPENING            ' ,  !  6: SHAPE
!           0:CIRCULAR ; 1:RECTANGULAR/TRAPEZOIDALE ; 2:
!
      CWDHU = OBS_CVT(J)%CWDTH(I1)
      CWDHD = OBS_CVT(J)%CWDTH(I2)
      CWTHU = OBS_CVT(J)%CWDTD(I1)
      CWTHD = OBS_CVT(J)%CWDTD(I2)
      CHTUP = OBS_CVT(J)%CHAUT(I1)
      CHTDW = OBS_CVT(J)%CHAUT(I2)
!
      AREUP = 0.D0
      IF(SHAPE.EQ.0) THEN         ! CIRCULAR SECTION
        GAMMA = MIN(HUP/CHTUP,1.D0) - 0.5D0
        DELTA = ASIN(GAMMA)
        AREUP = CHTUP*CHTUP * (2.D0*PI - DELTA + GAMMA) * 0.125D0
      ELSEIF(SHAPE.EQ.1) THEN     ! SQUARE OR TRAPEZOIDALE
        AREUP = MIN(HUP,CHTUP) * (CWDHU + CWTHU) * 0.5D0
      ENDIF
      AREDW = 0.D0
      IF(SHAPE.EQ.0) THEN         ! CIRCULAR SECTION
        GAMMA = MIN(HDW/CHTDW,1.D0) - 0.5D0
        DELTA = ASIN(GAMMA)
        AREDW = CHTDW*CHTDW * (2.D0*PI - DELTA + GAMMA) * 0.125D0
      ELSEIF(SHAPE.EQ.1) THEN     ! SQUARE OR TRAPEZOIDALE
        AREDW = MIN(HDW,CHTDW) * (CWDHD + CWTHD) * 0.5D0
      ENDIF
!
      GAMMA = HUP/CHTUP
      CDUP = 0.555D0 + 1.D0/GAMMA/110.D0 + 0.041D0*GAMMA
      KUP = 3.203D0*GAMMA**1.975D0 - 0.842D0*GAMMA**3.78D0
      GAMMA = HDW/CHTDW
!      CDDW = 0.555D0 + 1.D0/GAMMA/110.D0 + 0.041D0*GAMMA
!      KDW = 3.203D0*GAMMA**1.975D0 - 0.842D0*GAMMA**3.78D0
!     _________________________________________________________________
!     COMPUTE CRITICAL HYDRAULIC SLOPE FACTOR
!
!     &    '--------------------------------' ,  !   :
!     &    'OPENING DIAMETER                ' ,  !  6: CHAUT(2)
!     &    'OPENING HEIGTH                  ' ,  !  6: CHAUT(2)
!     &    'OPENING WIDTH AT THE BASE       ' ,  !  6: CWDTH(2)
!     &    'OPENING WIDTH AT THE CEILING    ' ,  !  6: CWDTD(2)
!     &    'SHAPE OF THE OPENING            ' ,  !  6: SHAPE
!           0:CIRCULAR ; 1:RECTANGULAR/TRAPEZOIDALE ; 2:
!     _________________________________________________________________
!     COMPUTE CUMULATIVE HEAD LOSS
!
!     &    '--------------------------------' ,  !   :
!     &    'ENTRANCE LOSS COEFFICIENT       ' ,  !  2: CLOES
!     &    'EXIT LOSS COEFFICIENT           ' ,  !  2: CLOSS
!     &    'FRICTION LOSS COEFFICIENT       ' ,  !  2: CFRIC
!
      CLEUP = OBS_CVT(J)%CLOES(I1)
      CLSDW = OBS_CVT(J)%CLOSS(I2)
      CFRIC = OBS_CVT(J)%CFRIC
!
      IF(HUP.GT.1.D-5.AND.SLUP.GT.CLVDW) THEN
!
      SELECT CASE(OLAW)
!     _________________________________________________________________
!     CARLIER'S FORMULATION
      CASE(1)
!
!   ~~> CULVERT IS IN OPEN CHANNEL HYDRAULICS MODE
        IF(SLUP.LT.(CLVUP+CHTUP) .AND. SLUP.LT.(CLVDW+CHTDW)) THEN
!
!      +> DOWNSTREAM CONTROL
          IF(HUP.LT.1.5D0*HDW) THEN
!
            CLOSS = CLEUP + CFRIC + CLSDW
            Q = AREDW*SQRT(2.D0*GRAV*(SLUP-SLDW)/CLOSS)
!
!      +> UPSTREAM CONTROL
          ELSE
!
            IF(SHAPE.EQ.0) THEN         ! CIRCULAR SECTION
            Q = CDUP*KUP*CHTUP**2.5D0
            ELSEIF(SHAPE.EQ.1) THEN     ! SQUARE OR TRAPEZOIDALE
            Q = 0.385D0*AREUP*SQRT(2.D0*GRAV*HUP)
            ENDIF
!
          ENDIF
!
!   ~~> CULVERT WORKS LIKE A FULL PIPE FLOW
        ELSE
!
!      +> ORIFICE FLOW
          IF(SLUP.GE.(CLVUP+CHTUP) .AND. SLDW.LT.(CLVDW+CHTDW)) THEN
!
            CLOSS = 1.D0 + CLEUP + CFRIC
            IF(SLUP.GE.(CLVDW+CHTDW)) THEN
              Q = AREUP*SQRT(2.D0*GRAV*(SLUP-CLVDW-CHTDW)/CLOSS)
!
            ELSE  ! ONLY POSSIBLE WITH STEEP ADVERSE SLOPE
              Q = AREUP*SQRT(2.D0*GRAV*(SLUP-SLDW)/CLOSS)
!
            ENDIF
!
!      +> FULLY PRESSURISED FLOW
          ELSE
!
            CLOSS =  CLEUP + CFRIC + CLSDW
            Q =  AREUP*SQRT(2.D0*GRAV*(SLUP-SLDW)/CLOSS)
!
          ENDIF
!
        ENDIF
!     _________________________________________________________________
!     BODHAINE (1968) & CARLIER (1976) FORMULATIONS
      CASE(2)
!
!      +> FREE SURFACE FLOW ( TYPE 1,2,3 )
        IF(HUP.LT.1.5D0*CHTUP.AND.SLDW.LE.(CLVDW+CHTDW)) THEN
!         CRITICAL SLOPE CALCULATION TO DIFFERENTIATE FTYP 1
          IF(SHAPE.EQ.0) THEN   ! CIRCULAR CULVERT
!           CRITICAL HYDRAULIC RADIUS
            TETA = 2.D0*ACOS((CHTUP-TWOTHIRDS*(HUP))/CHTUP)
            PERIM = TETA*CHTUP
            IF(PERIM.LT.1D-6) THEN
              WRITE(LU,*) 'OBS_CULVERT ERROR: PERIMETER IS ZERO'
              CALL PLANTE(1)
              STOP
            ENDIF
            RAYON = (0.125D0*(TETA-SIN(TETA))*(2.D0*CHTUP)**2)/PERIM
          ELSE   !  RECTANGULAR CULVERT
!           CRITICAL HYDRAULIC RADIUS
            RAYON = TWOTHIRDS*(HUP)*((CWDHU + CWTHU) * 0.5D0)
     &         /(2.D0*TWOTHIRDS*(HUP)+((CWDHU + CWTHU) * 0.5D0))
          ENDIF
          IF(RAYON.LT.1.D-6) THEN
            WRITE(LU,*) 'OBS_CULVERT ERROR: HYDRAULIC RADIUS IS ZERO'
            CALL PLANTE(1)
            STOP
          ENDIF
          SCRIT = GRAV*(TWOTHIRDS*(HUP))*FRIC**2/RAYON**FOURTHIRDS
          SLOPE = (CLVUP-CLVDW)/LONG
          IF(SLOPE.GE.SCRIT) THEN
!           CRITICAL DEPTH AT INLET - FLOW TYPE 1
            FTYP=1
!           ONLY INLET HEADLOSSES
            IF(CLEUP.LT.1.D-6) THEN
              WRITE(LU,*) 'OBS_CULVERT ERROR:',
     &                    ' INLET HEAD LOSS COEFFICIENT IS ZERO'
              CALL PLANTE(1)
              STOP
            ENDIF
            Q = AREUP*SQRT(TWOTHIRDS*GRAV*(HUP)/CLEUP)
          ELSE
!           SUBMERGED WEIR - FLOW TYPE 3
            IF(SLDW.GT.(TWOTHIRDS*(HUP)+CLVDW)) THEN
              FTYP=3
!             MEAN WATER DEPTH FOR HEADLOSSES CALCULATION
              HAST = 0.5D0*(SLUP-CLV)+0.5D0*(SLDW-CLV)
              IF(SHAPE.EQ.0) THEN !  --> CIRCULAR CULVERT
!               SECTION AT CULVERT OUTLET
                TETA = 2.D0*ACOS(((CHTDW/2.D0)*HDW)/(CHTDW/2.D0))
                SECT = 0.125D0*(TETA-SIN(TETA))*(2.D0*(CHTDW/2.D0))**2
!               MEAN HYDRAULIC RADIUS FOR HEADLOSSES CALCULATION
                TETAM = 2.D0*ACOS(((CHTDW/2.D0)-HAST)/(CHTDW/2.D0))
                PERIM = TETAM*(CHTDW/2.D0)
                IF(PERIM.LT.1.D-6) THEN
                  WRITE(LU,*) 'OBS_CULVERT ERROR: PERIMETER IS ZERO'
                  CALL PLANTE(1)
                  STOP
                ENDIF
                RAYON = (0.125D0*(TETAM-SIN(TETAM))
     &                                *(2.D0*(CHTDW/2.D0))**2)/PERIM
              ELSE   ! RECTANGULAR CULVERT
!               SECTION AT CULVERT OUTLET
                SECT = ((CWDHD+CWTHD)*0.5D0)*(SLDW-CLV)
                IF(2.D0*HAST+((CWDHD+CWTHD)*0.5D0).LT.1.D-6) THEN
                  WRITE(LU,*) 'OBS_CULVERT ERROR:',
     &                        ' NO WIDTH NOR MEAN WATER DEPTH'
                  CALL PLANTE(1)
                  STOP
                ENDIF
!               MEAN HYDRAULIC RADIUS FOR HEADLOSSES CALCULATION
                RAYON = HAST*((CWDHD+CWTHD)*0.5D0)/
     &                   (2.D0*HAST+(CWDHD+CWTHD)*0.5D0)
              ENDIF
              IF(RAYON.LT.1D-6) THEN
                WRITE(LU,*) 'OBS_CULVERT ERROR:',
     &                      ' WIDTH OR MEAN WATER DEPTH IS ZERO'
                CALL PLANTE(1)
                STOP
              ENDIF
!             LINEAR HEADLOSSES
              L = 2.D0*GRAV*LONG*FRIC**2/RAYON**FOURTHIRDS
              Q=SECT*SQRT(2.D0*GRAV*(SLUP-SLDW)
     &                           /(CLEUP+L+CLSDW+CVALV+CTRASH))
!
!             UNSUBMERGED WEIR - FLOW TYPE 2
!             CRITICAL WATER DEPTH ASSUMED EQUAL TO 
!             2/3 UPSTREAM WATER DEPTH AT CULVERT OUTLET
            ELSE
              FTYP=2
!             MEAN WATER DEPTH FOR HEADLOSSES CALCULATION
              HAST = (5.D0/6.D0)*(SLUP-CLV)
              IF(SHAPE.EQ.0) THEN !  --> CIRCULAR CULVERT
!               SECTION AT CULVERT OUTLET (CRITICAL DEPTH)
                TETA = 2.D0*ACOS(((CHTDW/2.D0)-(TWOTHIRDS
     &                                  *(HUP)))/(CHTDW/2.D0))
                SECT = 0.125D0*(TETA-SIN(TETA))*(2.D0*(CHTDW/2.D0))**2
!               MEAN HYDRAULIC RADIUS FOR HEADLOSSES CALCULATION
                TETAM = 2.D0*ACOS(((CHTDW/2.D0)-HAST)/(CHTDW/2.D0))
                PERIM = TETAM*(CHTDW/2.D0)
                IF(PERIM.LT.1.D-6) THEN
                  WRITE(LU,*) 'OBS_CULVERT ERROR: PERIMETER IS ZERO'
                  CALL PLANTE(1)
                  STOP
                ENDIF
                RAYON = (0.125D0*(TETAM-SIN(TETAM))
     &                            *(2.D0*(CHTDW/2.D0))**2)/PERIM
              ELSE     ! RECTANGULAR CULVERT
!               SECTION AT CULVERT OUTLET (CRITICAL DEPTH)
                SECT = ((CWDHD+CWTHD)*0.5D0)*
     &                                  (TWOTHIRDS*(SLUP-CLV))
                IF(2.D0*HAST+((CWDHD+CWTHD)*0.5D0).LT.1.D-6) THEN
                  WRITE(LU,*) 'OBS_CULVERT ERROR:',
     &                        ' NO WIDTH NOR MEAN WATER DEPTH'
                  CALL PLANTE(1)
                  STOP
                ENDIF
!               MEAN HYDRAULIC RADIUS FOR HEADLOSSES CALCULATION
                RAYON = HAST*((CWDHD+CWTHD)*0.5D0)/
     &                            (2.D0*HAST+((CWDHD+CWTHD)*0.5D0))
              ENDIF
              IF(RAYON.LT.1.D-6) THEN
                WRITE(LU,*) 'OBS_CULVERT ERROR:',
     &                      ' WIDTH OR MEAN WATER DEPTH IS ZERO'
                CALL PLANTE(1)
                STOP
              ENDIF
!             LINEAR HEADLOSSES
              L = 2.D0*GRAV*LONG*FRIC**2/RAYON**FOURTHIRDS
              IF(SLUP.GT.(CLV+TWOTHIRDS*(SLUP-CLV)))THEN
                Q = SECT*SQRT(2.D0*GRAV*
     &                   (SLUP-(CLV+TWOTHIRDS*(SLUP-CLV)))
     &                               /(CLEUP+L+CVALV+CLSDW+CTRASH))
              ELSE ! ONLY POSSIBLE WITH STEEP ADVERSE SLOPE
                Q = SECT*SQRT(2.D0*GRAV*(SLUP-SLDW)
     &                            /(CLEUP+L+CVALV+CLSDW+CTRASH))
              ENDIF
            ENDIF
          ENDIF
!
!       PRESSURE FLOW --> ORIFICE LAW (FTYP: 5,6)
        ELSEIF(((HUP).GE.1.5D0*CHTUP).AND.(HDW.LE.CHTDW)) THEN
!         MEAN WATER DEPTH RADIUS FOR HEADLOSSES CALCULATION
          HAST = CHTUP
          IF(SHAPE.EQ.0) THEN  ! --> CIRCULAR CULVERT
            SECT = PI*(CHTUP/2.D0)**2
            RAYON = (CHTUP/2.D0)*0.5D0
          ELSE   ! RECTANGULAR CULVERT
            SECT = ((CWDHU+CWTHU)*0.5D0)*CHTUP
            IF(2.D0*HAST+((CWDHU+CWTHU)*0.5D0).LT.1.D-6) THEN
              WRITE(LU,*) 'OBS_CULVERT ERROR:',
     &                    ' NO WIDTH NOR MEAN WATER DEPTH'
              CALL PLANTE(1)
              STOP
            ENDIF
!           MEAN HYDRAULIC RADIUS FOR HEADLOSSES CALCULATION
            RAYON = HAST*((CWDHU+CWTHU)*0.5D0)/
     &             (2.D0*HAST+2.D0*((CWDHU+CWTHU)*0.5D0))   
            IF(RAYON.LT.1.D-6) THEN
              WRITE(LU,*) 'OBS_CULVERT ERROR:',
     &                    ' WIDTH OR MEAN WATER DEPTH IS ZERO'
              CALL PLANTE(1)
              STOP
            ENDIF
          ENDIF
!         LINEAR HEADLOSSES
          L = 2.D0*GRAV*LONG*FRIC**2/RAYON**FOURTHIRDS

!         FLOW TYPE 6
          IF(LONG.GE.C56*CHTUP) THEN
            FTYP=6
            IF(SLUP.GT.(CLVDW+MIN(CHTUP,CHTDW))) THEN
              Q = SECT*SQRT(2.D0*GRAV*(SLUP-(CLVDW+
     &        MIN(CHTUP,CHTDW)))/(CLEUP+L+CVALV+CLSDW+CTRASH))
            ELSE ! ONLY POSSIBLE WITH STEEP ADVERSE SLOPE
              Q = SECT*SQRT(2.D0*GRAV*(SLUP-SLDW)
     &                   /(CLEUP+L+CVALV+CLSDW+CTRASH))
            ENDIF
!           FLOW TYPE 5
          ELSEIF(LONG.LT.C56*CHTUP) THEN
            FTYP=5
            Q=SECT*SQRT(2.D0*GRAV*(SLUP-CLV)
     &            /(CLOES5*CLEUP+CVALV5*CVALV+CTRASH))
          ENDIF
!
!       FLOW TYPE 4 - SUBMERGED OUTLET
        ELSEIF((HUP.GT.CHTUP).AND.(HDW.GT.CHTDW)) THEN
!       HYPOTHESIS : IF CLVDW+CHTDW<SLDW<SLUP<CLVUP+CHTUP FTYP 4 IS ALSO VALID
!       ELSEIF((S2-RD2).GT.H2) THEN
          FTYP=4
!         CULVERT SECTION TAKEN AT INLET
!         MEAN WATER DEPTH RADIUS FOR HEADLOSSES CALCULATION
          HAST = CHTUP
          IF(SHAPE.EQ.0) THEN  !  --> CIRCULAR CULVERT
            SECT = PI*(CHTUP/2.D0)**2
            RAYON = (CHTUP/2.D0)*0.5D0
          ELSE  ! RECTANGULAR CULVERT
            SECT = ((CWDHU+CWTHU)*0.5D0)*CHTUP
            IF(2.D0*HAST+((CWDHU+CWTHU)*0.5D0).LT.1.D-6) THEN
            WRITE(LU,*) 'OBS_CULVERT ERROR:',
     &                  ' NO WIDTH NOR MEAN WATER DEPTH'
            CALL PLANTE(1)
            STOP
          ENDIF
!         MEAN HYDRAULIC RADIUS FOR HEADLOSSES CALCULATION
          RAYON = HAST*((CWDHU+CWTHU)*0.5D0)/
     &                (2.D0*HAST+2.D0*((CWDHU+CWTHU)*0.5D0))  
          IF(RAYON.LT.1.D-6) THEN
            WRITE(LU,*) 'OBS_CULVERT ERROR:',
     &                  ' WIDTH OR MEAN WATER DEPTH IS ZERO'
            CALL PLANTE(1)
            STOP
          ENDIF
        ENDIF
!       LINEAR HEADLOSSES
        L = 2.D0*GRAV*LONG*FRIC**2/RAYON**FOURTHIRDS
        Q = SECT*SQRT(2.D0*GRAV*(SLUP-SLDW)
     &          /(CLEUP+L+CVALV+CLSDW+CTRASH))
!
!       IF WL ON BOTH SIDES IS LOWER THAN THE CULVERT
        ELSE
          FTYP=0
          Q=0.D0
        ENDIF
!
!     _________________________________________________________________
!     LAW UNKNOWN
      CASE DEFAULT
        Q = 0.D0
      END SELECT  ! (OLAW)
!
      ENDIF   ! ( HUP.GT.0.D0 )
!
      GET_CVT_HYDRAULICS = C*Q
!
!-----------------------------------------------------------------------
!
      RETURN
      END FUNCTION GET_CVT_HYDRAULICS
!
!=======================================================================
!
!                     ********************************
                      SUBROUTINE READ_FIC_CVT_SETTINGS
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
      OBS_CVT(J)%OLAW = 1
      OBS_CVT(J)%GEO%ALAX = 0.5D0
      OBS_CVT(J)%GEO%NLAX = 5
      OBS_CVT(J)%GEO%LINKS%RA = OBS_CVT(J)%GEO%EPAI
      OBS_CVT(J)%GEO%LINKS%RB = OBS_CVT(J)%GEO%EPAI
      OBS_CVT(J)%NPOND = ''
      OBS_CVT(J)%GEO%PONDID = 0
      OBS_CVT(J)%SHAPE = 0
      OBS_CVT(J)%VALVE = 0
      OBS_CVT(J)%CFRIC = 0.D0
      OBS_CVT(J)%CLOES = 0.D0
      OBS_CVT(J)%CLOSS = 1.D0
      OBS_CVT(J)%CHAUT = 1.D0
      OBS_CVT(J)%CWDTH = 1.D0
      OBS_CVT(J)%CWDTD = 1.D0
      OBS_CVT(J)%LEVELS = 0.D0
      OBS_CVT(J)%LONG = 1.D0
      OBS_CVT(J)%CVALV = 0.D0
      OBS_CVT(J)%C56 = 10.D0
      OBS_CVT(J)%CVALV5 = 0.D0
      OBS_CVT(J)%CLOES5 = 0.D0
      OBS_CVT(J)%CTRASH = 0.D0
      OBS_CVT(J)%FRIC = 0.01D0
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
      DO I=1,OBS_CVT(J)%NWORD
        K5 = VERIFY(OBS_CVT(J)%KWORD(I), ' ', BACK=.TRUE.)
        IF(OBS_CVT(J)%KWORD(I)(1:K5).EQ.STRING(K1:K2)) THEN
          K = I
        ENDIF
      ENDDO
!     _________________________________________________________________
!     SET THE VALUE OF THAT KEYWORD
!
      IF(K.EQ.1) THEN
        READ(STRING(K3:K4),*) OBS_CVT(J)%OLAW
      ELSEIF(K.EQ.2) THEN
        READ(STRING(K3:K4),*) OBS_CVT(J)%SHAPE
      ELSEIF(K.EQ.3) THEN
        READ(STRING(K3:K4),*) OBS_CVT(J)%VALVE
      ELSEIF(K.EQ.4) THEN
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
          READ(STRING(K3:K4),*) OBS_CVT(J)%LEVELS(1)
          OBS_CVT(J)%LEVELS(2) = OBS_CVT(J)%LEVELS(1)
        ELSEIF(I.EQ.2) THEN
          READ(STRING(K3:K4),*) OBS_CVT(J)%LEVELS(:)
        ELSE
          GOTO 101
        ENDIF
      ELSEIF(K.EQ.5 .OR. K.EQ.6) THEN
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
          READ(STRING(K3:K4),*) OBS_CVT(J)%CHAUT(1)
          OBS_CVT(J)%CHAUT(2) = OBS_CVT(J)%CHAUT(1)
        ELSEIF(I.EQ.2) THEN
          READ(STRING(K3:K4),*) OBS_CVT(J)%CHAUT(:)
        ELSE
          GOTO 101
        ENDIF
      ELSEIF(K.EQ.7) THEN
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
          READ(STRING(K3:K4),*) OBS_CVT(J)%CWDTH(1)
          OBS_CVT(J)%CWDTH(2) = OBS_CVT(J)%CWDTH(1)
        ELSEIF(I.EQ.2) THEN
          READ(STRING(K3:K4),*) OBS_CVT(J)%CWDTH(:)
        ELSE
          GOTO 101
        ENDIF
!     IF WIDTH AT THE CEILING NOT GIVEN BY USER
!     IT IS ASSUMED TO BE A SQUARE CULVERT AND EQUAL
!     TO WIDTH AT THE BOTTOM
        OBS_CVT(J)%CWDTD(:)=OBS_CVT(J)%CWDTH(:)
!     IF WIDTH AT THE CEILING IS GIVEN BY USER? THE VALUE
!     SET IN THE PREVIOUS LINE IS OVERWRITTEN IN THE NEXT LINES
      ELSEIF(K.EQ.8) THEN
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
          READ(STRING(K3:K4),*) OBS_CVT(J)%CWDTD(1)
          OBS_CVT(J)%CWDTD(2) = OBS_CVT(J)%CWDTD(1)
        ELSEIF(I.EQ.2) THEN
          READ(STRING(K3:K4),*) OBS_CVT(J)%CWDTD(:)
        ELSE
          GOTO 101
        ENDIF
      ELSEIF(K.EQ.9) THEN
        READ(STRING(K3:K4),*) OBS_CVT(J)%LONG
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
          READ(STRING(K3:K4),*) OBS_CVT(J)%CLOES(1)
          OBS_CVT(J)%CLOES(2) = OBS_CVT(J)%CLOES(1)
        ELSEIF(I.EQ.2) THEN
          READ(STRING(K3:K4),*) OBS_CVT(J)%CLOES(:)
        ELSE
          GOTO 101
        ENDIF
      ELSEIF(K.EQ.11) THEN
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
          READ(STRING(K3:K4),*) OBS_CVT(J)%CLOSS(1)
          OBS_CVT(J)%CLOSS(2) = OBS_CVT(J)%CLOSS(1)
        ELSEIF(I.EQ.2) THEN
          READ(STRING(K3:K4),*) OBS_CVT(J)%CLOSS(:)
        ELSE
          GOTO 101
        ENDIF
      ELSEIF(K.EQ.12) THEN
        READ(STRING(K3:K4),*) OBS_CVT(J)%CFRIC
      ELSEIF(K.EQ.13) THEN
        READ(STRING(K3:K4),*) OBS_CVT(J)%CVALV
      ELSEIF(K.EQ.14) THEN
        READ(STRING(K3:K4),*) OBS_CVT(J)%C56
      ELSEIF(K.EQ.15) THEN
        READ(STRING(K3:K4),*) OBS_CVT(J)%CVALV5
      ELSEIF(K.EQ.16) THEN
        READ(STRING(K3:K4),*) OBS_CVT(J)%CLOES5
      ELSEIF(K.EQ.17) THEN
        READ(STRING(K3:K4),*) OBS_CVT(J)%CTRASH
      ELSEIF(K.EQ.18) THEN
        READ(STRING(K3:K4),*) OBS_CVT(J)%FRIC
      ELSEIF(K.EQ.19) THEN
        READ(STRING(K3:K4),*) OBS_CVT(J)%GEO%ALAX
      ELSEIF(K.EQ.20) THEN
        READ(STRING(K3:K4),*) OBS_CVT(J)%GEO%NLAX
      ELSEIF(K.EQ.21) THEN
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
          READ(STRING(K3:K4),*) OBS_CVT(J)%GEO%LINKS%RA
          OBS_CVT(J)%GEO%LINKS%RB = OBS_CVT(J)%GEO%LINKS%RA
        ELSEIF(I.EQ.2) THEN
          READ(STRING(K3:K4),*)
     &      OBS_CVT(J)%GEO%LINKS%RA,OBS_CVT(J)%GEO%LINKS%RB
        ELSE
          GOTO 101
        ENDIF
      ELSEIF(K.EQ.22) THEN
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
          OBS_CVT(J)%NPOND(1)(1:) = TRIM(STRING(K3:K4))
          OBS_CVT(J)%GEO%PONDID = -1
        ELSE
!         BOTH ARE PONDS
          OBS_CVT(J)%NPOND(1)(1:) = TRIM(STRING(K3:K1-1))
          OBS_CVT(J)%NPOND(2)(1:) = TRIM(STRING(K1:K4))
          OBS_CVT(J)%GEO%PONDID = -2
        ENDIF
      ELSE
        GOTO 201
      ENDIF
!
      GOTO 100
!
 101  CONTINUE
      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_CVT_SETTINGS'
      WRITE(LU,*) '    THE CULVERT DEFINITION IS EXPECTING SINGLE'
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
                        SUBROUTINE GET_CVT_FLOWSRCE
!                       ***************************
!
     &( GEO,VAR,SMH,FU,FV,SUMQ,GRAV,AT,LT,DT,NPOIN,ENTET )
!
!***********************************************************************
! BIEF   V9P1
!***********************************************************************
!
!brief    Set the 1D flow transfer through all PAIRs, calling on
!+        GET_CVT_HYDRAULICS multiple times.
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
      INTEGER PA,PB,NT,JPOIN,KMATE,I
      LOGICAL COMPUTE
      DOUBLE PRECISION YU,YD,HU,HD,ZU,ZD,UU,UD,VU,VD,UVU,UVD,QIJ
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
        HU = OBS_PND(GEO%PONDID(1))%WLVL
        ZU = 0.D0
        UU = 0.D0
        VU = 0.D0
      ELSE
        HU = S_SMOOTH(PA,VAR%H,NT,GEO) + S_SMOOTH(PA,VAR%Z(1,1),NT,GEO)
        ZU = VAR%Z(PA,1)
        UU = S_SMOOTH( PA,VAR%U,NT,GEO )
        VU = S_SMOOTH( PA,VAR%V,NT,GEO )
      ENDIF
!
      PB = GEO%LINKS%PB
      IF(PB.EQ.0) THEN
        HD = OBS_PND(GEO%PONDID(2))%WLVL
        ZD = 0.D0
        UD = 0.D0
        VD = 0.D0
      ELSE
        HD = S_SMOOTH(PB,VAR%H,NT,GEO) + S_SMOOTH(PB,VAR%Z(1,1),NT,GEO)
        ZD = VAR%Z(PB,1)
        UD = S_SMOOTH(PB,VAR%U,NT,GEO)
        VD = S_SMOOTH(PB,VAR%V,NT,GEO)
      ENDIF
!
      UVU = (UU**2+VU**2)/(2.D0*GRAV)
      UVD = (UD**2+VD**2)/(2.D0*GRAV)
!
      YU = GEO%LINKS%ZA
      YD = GEO%LINKS%ZB
!     _________________________________________________________________
!
!     ~~~> HARSH CHECKING FOR CONSISTENCY OF LEVELS
      COMPUTE = .TRUE.
      IF(HU.GE.HD) THEN
        COMPUTE = COMPUTE.AND.(ZU.LE.OBS_CVT(GEO%OBJ)%LEVELS(1))
      ENDIF
      IF(HD.GE.HU) THEN
        COMPUTE = COMPUTE.AND.(ZD.LE.OBS_CVT(GEO%OBJ)%LEVELS(2))
      ENDIF
!     _________________________________________________________________
!
!       ~~~> TARGET DISCHARGE
      IF(COMPUTE) THEN
        QIJ = GET_CVT_HYDRAULICS(AT,LT,GRAV,GEO%OBJ,YU,YD,HU,HD,UVU,UVD)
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
4020  FORMAT(10X,'DISCHAGE THROUGH ',A12,': ', G16.7 ,' M3/S')

!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_CVT_FLOWSRCE
!
!=======================================================================
!
!                       ***************************
                        SUBROUTINE GET_CVT_TRACSRCE
!                       ***************************
!
     &( GEO,VAR,TSCEXP,DT,SUMQ,NPOIN,ENTET )
!
!***********************************************************************
! BIEF   V9P1
!***********************************************************************
!
!brief    Set the 1D tracer transfer through all PAIRs, given a
!+        computed flow by GET_CVT_FLOWSRCE.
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
!     ~~~> RECORDED FLOW THROUGH THE CULVERT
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
      END SUBROUTINE GET_CVT_TRACSRCE
!
!=======================================================================
!
      END MODULE OBS_CULVERT
