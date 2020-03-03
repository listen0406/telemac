!                       ******************
                        SUBROUTINE FLUX_FV
!                       ******************
!
     & (WINF,NPOIN,EPS,G,W,XNEBOR,YNEBOR,NPTFR,LIMPRO,NBOR,KDIR,KDDL,
     &  FLUSCE,NUBO,VNOIN,FLUX,FLUSORT,FLUENT,NELEM,NSEG,X,Y,ZF,DMIN,
     &  KNEU,FLBOR,ELTSEG,IFABOR,MESH,NELMAX,DT,AIRS,IKLE,AIRE,HBOR,
     &  UBOR,VBOR,NORDRE,CMI,JMI,DJX,DJY,DX,DY,DTHAUT,CFLWTD,DPX,DPY,
     &  IVIS,PROPNU,FLUHBTEMP,BETA,DSZ,AIRST,HC,FLUXTEMP,NTRAC,HROPT,
     &  ICIN,LEO,LT,TMAX,AT,GPRDTIME,NEISEG,CORR_I,CORR_J,
     & CORR_HL,CORR_HR,CORR_UL,CORR_UR,CORR_VL,CORR_VR,CORR_ZL,CORR_ZR)
!
!***********************************************************************
! TELEMAC2D   V8P1
!***********************************************************************
!
!brief    Compute fluxes for finite volume numerical schemes
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| AIRE           |-->| ELEMENT AREA
!| AIRS           |-->| CELL AREA
!| AIRST          |-->| AREA OF SUB-TRIANGLES (SECOND ORDER)
!| AT             |-->| TIME
!| BETA           |-->|  EXTRAPOLATION COEFFICIENT
!| CFLWTD         |-->| WANTED CFL NUMBER
!| CMI            |-->| COORDINATES OF MIDDLE PONTS OF EDGES
!| DJX,DJY        |-->| GRADIENTS PER TRIANGLE
!| DMIN           |<--| MINIMUM DISTANCE
!| DPX,DPY        |-->| GRADIENT OF P1 BASE FUNCTIONS
!| DSZ            |-->| VARIATION OF Z FOR ORDRE 2
!| DT             |<->| TIME STEP
!| DTHAUT         |-->| CHARACTERISTIC LENGTH (DX) USED FOR CFL
!| DX,DY          |---| WORKING TABLES
!| ELTSEG         |-->| SEGMENT NUMBERS PER ELEMENT
!| EPS            |-->| TOLERENCE FOR WATER DEPTH
!| FLBOR          |<--| IN AND OUT WATER MASS FLUX
!| FLUHBTEMP      |<->| BORD FLUX FOR TRACER
!| FLUSCE         |-->| SOURCE FLUXES
!| FLUTENT,FLUTSOR|<--| TRACER FLUX AT THE INLET AND OUTLET
!| FLUX           |---| FLUX
!| FLUXTEMP       |<->| FLUX FOR TRACER
!| G              |-->| GRAVITY
!| GPRDTIME       |-->| TEST IF TIME STEP BIGGER THAN GRAPHIC OUTPUT
!| HBOR           |-->| IMPOSED VALUE FOR H
!| HC             |<->| H RECONSTRUCTED (ORDER 2) CORRECTED
!| HROPT          |-->| OPTION FOR HYDROSTATIC RECONSTRUCTION:
!|                |   | 1:AUDUSSE, 2: CHEN
!| ICIN           |-->| WHICH SCHEME
!| IFABOR         |-->| ELEMENTS BEHIND THE EDGES OF A TRIANGLE
!| IKLE           |-->| INDICES OF NODES FOR TRIANGLE
!| IVIS           |-->| OPTION FOR THE DIFFUSION OF VELOCITIES
!| JMI            |-->| NUMBER OF THE TRIANGLE IN WHICH IS LOCATED
!| KDDL           |-->| CONVENTION FOR FREE POINTS (BC)
!| KDIR           |-->| CONVENTION FOR DIRICHLET POINTS
!| KNEU           |-->| CONVENTION NEUMANN POINTS
!| LIMPRO         |-->| TYPES OF BOUNDARY CONDITION
!| LT             |-->| NUMBER OF TIME STEP
!| NBOR           |-->| GLOBAL INDICES FOR BORD NODES
!| NELEM          |-->| NUMBER OF ELEMENTS
!| NELMAX         |-->| MAXIMUM NUMBER OF ELEMENTS
!| NORDRE         |-->| SCHEME ORDER
!| NPOIN          |-->| TOTAL NUMBER OF NODES
!| NPTFR          |-->| TOTAL NUMBER OF BOUNDARY NODES
!| NSEG           |-->| NUMBER OF EDGES
!| NTRAC          |-->| NUMBER OF TRACERS
!| NUBO           |-->| GLOBAL INDICES OF EDGE EXTREMITIES
!| PROPNU         |-->| COEFFICIENT OF MOLECULAR DIFFUSION
!| TMAX           |-->| FINAL TIME
!| UBOR           |-->| IMPOSED VALUES FOR U
!| VBOR           |-->| IMPOSED VALUES FOR V
!| VNOIN          |-->| NORMAL TO THE INTERFACE
!| W              |<->| WORKING TABLE
!| WINF           |-->| BOUNDARY CONDITIONS COMPUTED BY BORD
!| X,Y            |-->| COORDINATES FOR MESH NODES
!| XNEBOR,YNEBOR  |-->| NORMAL TO BOUNDARY POINTS
!| ZF             |-->| BED TOPOGRAPHY (BATHYMETRY)
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF_DEF
      USE BIEF
      USE DECLARATIONS_TELEMAC2D, ONLY : PTINIG
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      LOGICAL, INTENT(INOUT) :: LEO
      INTEGER, INTENT(IN) :: NPOIN,NPTFR,LIMPRO(NPTFR,6),NBOR(NPTFR)
      INTEGER, INTENT(IN) :: KDIR,KDDL,NUBO(2,*),NELEM,NSEG,KNEU
      INTEGER, INTENT(IN) :: ELTSEG(NELEM,3),IFABOR(NELEM,*),NELMAX
      INTEGER, INTENT(IN) :: IKLE(NELMAX,3),NORDRE,JMI(*),IVIS,NTRAC
      INTEGER, INTENT(IN) :: HROPT,ICIN,LT,NEISEG(2,NSEG)
      DOUBLE PRECISION, INTENT(IN) :: EPS,G,XNEBOR(2*NPTFR)
      DOUBLE PRECISION, INTENT(IN) :: YNEBOR(2*NPTFR),VNOIN(3,*)
      DOUBLE PRECISION, INTENT(IN) :: X(NPOIN),Y(NPOIN),ZF(NPOIN)
      DOUBLE PRECISION, INTENT(IN) :: AIRS(NPOIN),AIRE(NELEM),TMAX
      DOUBLE PRECISION, INTENT(IN) :: HBOR(NPTFR),UBOR(NPTFR),AT
      DOUBLE PRECISION, INTENT(IN) :: VBOR(NPTFR),CMI(NSEG,2)
      DOUBLE PRECISION, INTENT(IN) :: DSZ(2,NSEG),AIRST(2,NSEG)
      DOUBLE PRECISION, INTENT(IN) :: DTHAUT(NPOIN),CFLWTD,PROPNU
      DOUBLE PRECISION, INTENT(IN)    :: DPX(3,NELMAX),DPY(3,NELMAX)
      DOUBLE PRECISION, INTENT(IN)    :: GPRDTIME
      DOUBLE PRECISION, INTENT(IN) :: CORR_HL(NSEG),CORR_HR(NSEG)
      DOUBLE PRECISION, INTENT(IN) :: CORR_UL(NSEG),CORR_UR(NSEG)
      DOUBLE PRECISION, INTENT(IN) :: CORR_VL(NSEG),CORR_VR(NSEG)
      DOUBLE PRECISION, INTENT(IN) :: CORR_ZL(NSEG),CORR_ZR(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: WINF(3,*),FLUSCE(3,NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: FLUX(NPOIN,3),FLUSORT,FLUENT
      DOUBLE PRECISION, INTENT(INOUT) :: DMIN,DJX(3,NELMAX),CORR_I(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: DJY(3,NELMAX),BETA,CORR_J(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: DX(3,NPOIN),DY(3,NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: HC(2,NSEG),DT,W(3,NPOIN)
      TYPE(BIEF_OBJ) , INTENT(INOUT) :: FLUXTEMP,FLBOR,FLUHBTEMP
      TYPE(BIEF_MESH), INTENT(INOUT) :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      LOGICAL :: THEEND
      INTEGER :: IS
      DOUBLE PRECISION :: RESTE
!
!-----------------------------------------------------------------------
!
!     ***********************
      IF(ICIN.EQ.0) THEN
!     ***********************
!
!      WINF CONTAINS BORDVALUE AFTER THE USE OF RIEMANN INVARIANTS
!
        CALL FLUSEW
!
     &     (WINF,NPOIN,EPS,G,W,XNEBOR,YNEBOR,
     &      NPTFR,LIMPRO,NBOR,KDIR,KDDL)
!
!        CALL FLUROE(W,FLUSCE,NUBO,VNOIN,
!     &              WINF,FLUX,FLUSORT,FLUENT,NELEM,NSEG,NPTFR,
!     &              NPOIN,X,Y,ZF,EPS,DMIN,G,
!     &              XNEBOR,YNEBOR,LIMPRO,NBOR,KDIR,KNEU,KDDL,FLBOR,
!     &              ELTSEG,IFABOR,MESH)
!
!
        CALL HYD_FV(NPOIN,NELEM,NSEG,NUBO,G,W,ZF,VNOIN,
     &              X,Y,ELTSEG,FLUX,IFABOR,HROPT,ICIN,
     &              DT,DTHAUT,NEISEG,CORR_I,CORR_J,
     &              CORR_HL,CORR_HR,CORR_UL,CORR_UR,CORR_VL,
     &              CORR_VR,CORR_ZL,CORR_ZR)
!
      CALL CDL_ROE(NPTFR,NBOR,LIMPRO,KDIR,KDDL,KNEU,WINF,XNEBOR,YNEBOR,
     &             FLUX,W,G,FLBOR,NPOIN)
!
      IF(NCSIZE.GT.1)THEN
        CALL PARCOM2(FLUX(:,1),FLUX(:,2),FLUX(:,3),NPOIN,1,2,3,MESH)
      ENDIF
!
!     ***********************
      ELSEIF(ICIN.EQ.1) THEN
!     ***********************
!
!
! COMPUTE HYDRAULIC FLUXES
        CALL HYD_FV(NPOIN,NELEM,NSEG,NUBO,G,W,ZF,VNOIN,
     &              X,Y,ELTSEG,FLUX,IFABOR,HROPT,ICIN,
     &              DT,DTHAUT,NEISEG,CORR_I,CORR_J,
     &              CORR_HL,CORR_HR,CORR_UL,CORR_UR,CORR_VL,
     &              CORR_VR,CORR_ZL,CORR_ZR)
!
!        CALL FLUHYD
!     &        (NPOIN,NELMAX,NSEG,NPTFR,NUBO,G,DT,X,Y,AIRS,IKLE,AIRE,
!     &         W,ZF,VNOIN,FLUX,NBOR,LIMPRO,XNEBOR,YNEBOR,KDIR,KNEU,
!     &         HBOR,UBOR,VBOR,FLUENT,FLUSORT,NORDRE,CMI,JMI,
!     &         DJX,DJY,DX,DY,DTHAUT,CFLWTD,FLBOR,
!     &         DPX,DPY,IVIS,PROPNU,FLUHBTEMP,BETA,DSZ,AIRST,HC,FLUXTEMP,
!     &         NTRAC,ELTSEG,IFABOR,MESH)
!
!     BOUNDARY CONDITION TREATMENT
        CALL CDL_CIN(NPOIN,NPTFR,NBOR,LIMPRO,XNEBOR,YNEBOR,KDIR,KNEU,
     &           G,HBOR,UBOR,VBOR,W,FLUX,FLUENT,FLUSORT,FLBOR,
     &           DTHAUT,DT,CFLWTD,FLUHBTEMP,NTRAC,MESH)
      IF(NCSIZE.GT.1)THEN
        CALL PARCOM2(FLUX(:,1),FLUX(:,2),FLUX(:,3),NPOIN,1,2,3,MESH)
      ENDIF
!
      IF(NORDRE.EQ.2)THEN
        THEEND =.FALSE.
        LEO    =.FALSE.
        IF((TMAX-AT).LE.DT)THEEND=.TRUE. !LAST TIME STEP
!       ADAPT DT TO TAKE INTO ACCOUNT GRAPHIC OUTPUT
        IS=CEILING(AT/GPRDTIME)
        RESTE=IS*GPRDTIME-AT
!
        IF(THEEND.OR.
     &    (RESTE.LE.DT.AND.
     &     RESTE.GT.EPSILON(RESTE).AND.LT.GT.PTINIG))THEN
!         HERE THERE IS GRAPHICAL OUTPUT
          LEO = .TRUE.
          DT=MIN(RESTE,DT)
        ENDIF
      ENDIF
!
!     END OF GRAPHICAL OUTPUT
!
!-----------------------------------------------------------------------
!
      DT = MIN(DT,TMAX-AT)
!
!     ***********************
      ELSEIF(ICIN.EQ.2) THEN
!     ***********************
!

!     FOR PARALLESM
!INFLOW AND OUTFLOWS
!
      CALL FLUSEW(WINF,NPOIN,EPS,G,W,XNEBOR,YNEBOR,
     &            NPTFR,LIMPRO,NBOR,KDIR,KDDL)
!
!-----------------------------------------------------------------------
! FLUX COMPUTATION

        CALL HYD_FV(NPOIN,NELEM,NSEG,NUBO,G,W,ZF,VNOIN,
     &              X,Y,ELTSEG,FLUX,IFABOR,HROPT,ICIN,
     &              DT,DTHAUT,NEISEG,CORR_I,CORR_J,
     &              CORR_HL,CORR_HR,CORR_UL,CORR_UR,CORR_VL,
     &              CORR_VR,CORR_ZL,CORR_ZR)
!
!     BOUNDARY CONDITIONS
      CALL CDL_FV(NPOIN,NPTFR,NBOR,LIMPRO,XNEBOR,YNEBOR,
     &            W,FLUX,FLUENT,FLUSORT,FLBOR,EPS,ZF,
     &            G,HBOR,UBOR,VBOR,MESH,DT,DTHAUT,ICIN)
! FOR PARALLESM
      IF(NCSIZE.GT.1)THEN
        CALL PARCOM2(FLUX(:,1),FLUX(:,2),FLUX(:,3),NPOIN,1,2,3,MESH)
      ENDIF
!
!-----------------------------------------------------------------------
!
!     ***********************
      ELSE IF(ICIN.EQ.3) THEN
!     ***********************
!
!INFLOW AND OUTFLOWS ! USELESS
!
!      CALL FLUSEW(WINF,NPOIN,EPS,G,W,XNEBOR,YNEBOR,
!     &            NPTFR,LIMPRO,NBOR,KDIR,KDDL)
!
!-----------------------------------------------------------------------
! FLUX COMPUTATION


        CALL HYD_FV(NPOIN,NELEM,NSEG,NUBO,G,W,ZF,VNOIN,
     &              X,Y,ELTSEG,FLUX,IFABOR,HROPT,ICIN,
     &              DT,DTHAUT,NEISEG,CORR_I,CORR_J,
     &              CORR_HL,CORR_HR,CORR_UL,CORR_UR,CORR_VL,
     &              CORR_VR,CORR_ZL,CORR_ZR)
!
!     BOUNDARY CONDITIONS
      CALL CDL_FV(NPOIN,NPTFR,NBOR,LIMPRO,XNEBOR,YNEBOR,
     &            W,FLUX,FLUENT,FLUSORT,FLBOR,EPS,ZF,
     &            G,HBOR,UBOR,VBOR,MESH,DT,DTHAUT,ICIN)

!     FOR PARALLESM
      IF(NCSIZE.GT.1)THEN
        CALL PARCOM2(FLUX(:,1),FLUX(:,2),FLUX(:,3),NPOIN,1,2,3,MESH)
      ENDIF
!
!-----------------------------------------------------------------------
!
!    *****************************
      ELSE IF(ICIN.EQ.4) THEN
!    *****************************
!
! INFLOW AND OUTFLOWS
!
!      CALL FLUSEW(WINF,NPOIN,EPS,G,W,XNEBOR,YNEBOR,
!     &            NPTFR,LIMPRO,NBOR,KDIR,KDDL)
!
!-----------------------------------------------------------------------
!  FLUX COMPUTATION
!
        CALL HYD_FV(NPOIN,NELEM,NSEG,NUBO,G,W,ZF,VNOIN,
     &              X,Y,ELTSEG,FLUX,IFABOR,HROPT,ICIN,
     &              DT,DTHAUT,NEISEG,CORR_I,CORR_J,
     &              CORR_HL,CORR_HR,CORR_UL,CORR_UR,CORR_VL,
     &              CORR_VR,CORR_ZL,CORR_ZR)
!
!     FOR PARALLESM
      IF(NCSIZE.GT.1)THEN
        CALL PARCOM2(FLUX(:,1),FLUX(:,2),FLUX(:,3),NPOIN,1,2,3,MESH)
      ENDIF
!
!     BOUNDARY CONDITIONS
      CALL CDL_FV(NPOIN,NPTFR,NBOR,LIMPRO,XNEBOR,YNEBOR,
     &            W,FLUX,FLUENT,FLUSORT,FLBOR,EPS,ZF,
     &            G,HBOR,UBOR,VBOR,MESH,DT,DTHAUT,ICIN)
!
!-----------------------------------------------------------------------
!
!    *****************************
      ELSEIF(ICIN.EQ.5) THEN
!    *****************************
!
! INFLOW AND OUTFLOWS
!
!      CALL FLUSEW
!     &   (WINF,NPOIN,EPS,G,W,XNEBOR,YNEBOR,
!     &    NPTFR,LIMPRO,NBOR,KDIR,KDDL)
!
!-----------------------------------------------------------------------
!  FLUX COMPUTATION
        CALL HYD_FV(NPOIN,NELEM,NSEG,NUBO,G,W,ZF,VNOIN,
     &              X,Y,ELTSEG,FLUX,IFABOR,HROPT,ICIN,
     &              DT,DTHAUT,NEISEG,CORR_I,CORR_J,
     &              CORR_HL,CORR_HR,CORR_UL,CORR_UR,CORR_VL,
     &              CORR_VR,CORR_ZL,CORR_ZR)
!
!     BOUNDARY CONDITIONS
      CALL CDL_FV(NPOIN,NPTFR,NBOR,LIMPRO,XNEBOR,YNEBOR,
     &            W,FLUX,FLUENT,FLUSORT,FLBOR,EPS,ZF,
     &            G,HBOR,UBOR,VBOR,MESH,DT,DTHAUT,ICIN)
!
!-----------------------------------------------------------------------
!
      ENDIF
!
      RETURN
      END
