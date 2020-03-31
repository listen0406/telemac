!                       ******************
                        SUBROUTINE FLUX_FV
!                       ******************
!
     &(WINF,NPOIN,EPS,G,W,XNEBOR,YNEBOR,NPTFR,LIMPRO,NBOR,KDIR,KDDL,
     & NUBO,VNOIN,FLUX,FLUSORT,FLUENT,NELEM,NSEG,X,Y,ZF,KNEU,FLBOR,
     & ELTSEG,IFABOR,MESH,DT,HBOR,UBOR,VBOR,NORDRE,DTHAUT,CFLWTD,
     & FLUHBTEMP,FLUHTEMP,NTRAC,HROPT,ICIN,LEO,LT,TMAX,AT,GPRDTIME,
     & NEISEG,CORR_I,CORR_J,CORR_HL,CORR_HR,CORR_UL,CORR_UR,
     & CORR_VL,CORR_VR,CORR_ZL,CORR_ZR)
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!>@brief    Compute fluxes for finite volume numerical schemes
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param  [in]      AT         TIME
!>@param  [in]      CFLWTD     WANTED CFL NUMBER
!>@param  [in]      CORR_HL    2ND ORDER CORRECTION FOR WATER DETPH
!>@param  [in]      CORR_HR    2ND ORDER CORRECTION FOR WATER DEPTH
!>@param  [in]      CORR_I     2ND ORDER CORRECTION FOR SLOPE TERM
!>@param  [in]      CORR_J     2ND ORDER CORRECTION FOR SLOPE TERM
!>@param  [in]      CORR_UL    2ND ORDER CORRECTION FOR VELOCITY
!>@param  [in]      CORR_UR    2ND ORDER CORRECTION FOR VELOCITY
!>@param  [in]      CORR_VL    2ND ORDER CORRECTION FOR VELOCITY
!>@param  [in]      CORR_VR    2ND ORDER CORRECTION FOR VELOCITY
!>@param  [in]      CORR_ZL    2ND ORDER CORRECTION FOR BOTTOM
!>@param  [in]      CORR_ZR    2ND ORDER CORRECTION FOR BOTTOM
!>@param  [in]      DT         TIME STEP
!>@param  [in]      DTHAUT     CHARACTERISTIC LENGTH USED FOR CFL
!>@param  [in]      DX,DY      WORKING TABLES
!>@param  [in]      ELTSEG     SEGMENT NUMBERS PER ELEMENT
!>@param  [in]      EPS        TOLERENCE FOR WATER DEPTH
!>@param  [in]      FLBOR      IN AND OUT WATER MASS FLUX
!>@param  [in,out]  FLUHBOR    BORD FLUX FOR TRACER
!>@param  [in,out]  FLUXT      FLUX FOR TRACER
!>@param  [in,out]  FLUTENT    TRACER FLUX AT THE INLET AND OUTLET
!>@param  [in,out]  FLUTSOR    TRACER FLUX AT THE INLET AND OUTLET
!>@param  [in,out]  FLUX       FLUX
!>@param  [in]      G          GRAVITY
!>@param  [in]      GPRDTIME   TEST TIME STEP BIGGER THAN GRAPHIC OUTPUT
!>@param  [in]      HBOR       IMPOSED VALUE FOR H
!>@param  [in]      HROPT      OPTION FOR HYDROSTATIC RECONSTRUCTION:
!!                             1:AUDUSSE, 2: CHEN
!>@param  [in]      ICIN       WHICH SCHEME
!>@param  [in]      IFABOR     ELEMENTS BEHIND THE EDGES OF A TRIANGLE
!>@param  [in]      KDDL       CONVENTION FOR FREE POINTS (BC)
!>@param  [in]      KDIR       CONVENTION FOR DIRICHLET POINTS
!>@param  [in]      KNEU       CONVENTION NEUMANN POINTS
!>@param  [in]      LIMPRO     TYPES OF BOUNDARY CONDITION
!>@param  [in]      LT         NUMBER OF TIME STEP
!>@param  [in]      NBOR       GLOBAL INDICES FOR BORD NODES
!>@param  [in]      NEISEG     NEIGHBORS OF SEGMENT (FOR LIMITER)
!>@param  [in]      NELEM      NUMBER OF ELEMENTS
!>@param  [in]      NORDRE     SCHEME ORDER
!>@param  [in]      NPOIN      TOTAL NUMBER OF NODES
!>@param  [in]      NPTFR      TOTAL NUMBER OF BOUNDARY NODES
!>@param  [in]      NSEG       NUMBER OF EDGES
!>@param  [in]      NTRAC      NUMBER OF TRACERS
!>@param  [in]      NUBO       GLOBAL INDICES OF EDGE EXTREMITIES
!>@param  [in]      TMAX       FINAL TIME
!>@param  [in]      UBOR       IMPOSED VALUES FOR U
!>@param  [in]      VBOR       IMPOSED VALUES FOR V
!>@param  [in]      VNOIN      NORMAL TO THE INTERFACE
!>@param  [in,out]  W          WORKING TABLE CONTAINING H,HU,HV
!>@param  [in]      WINF       BOUNDARY CONDITIONS COMPUTED BY BORD
!>@param  [in]      X          X-COORDINATES FOR MESH NODES
!>@param  [in]      XNEBOR     NORMAL TO BOUNDARY POINTS
!>@param  [in]      Y          Y-COORDINATES FOR MESH NODES
!>@param  [in]      YNEBOR     NORMAL TO BOUNDARY POINTS
!>@param  [in]      ZF         BED TOPOGRAPHY (BATHYMETRY)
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
      INTEGER, INTENT(IN) :: ELTSEG(NELEM,3),IFABOR(NELEM,*)
      INTEGER, INTENT(IN) :: NORDRE,NTRAC
      INTEGER, INTENT(IN) :: HROPT,ICIN,LT,NEISEG(2,NSEG)
      DOUBLE PRECISION, INTENT(IN) :: EPS,G,XNEBOR(2*NPTFR)
      DOUBLE PRECISION, INTENT(IN) :: YNEBOR(2*NPTFR),VNOIN(3,*)
      DOUBLE PRECISION, INTENT(IN) :: X(NPOIN),Y(NPOIN),ZF(NPOIN)
      DOUBLE PRECISION, INTENT(IN) :: TMAX
      DOUBLE PRECISION, INTENT(IN) :: HBOR(NPTFR),UBOR(NPTFR),AT
      DOUBLE PRECISION, INTENT(IN) :: VBOR(NPTFR)
      DOUBLE PRECISION, INTENT(IN) :: DTHAUT(NPOIN),CFLWTD
      DOUBLE PRECISION, INTENT(IN)    :: GPRDTIME
      DOUBLE PRECISION, INTENT(IN) :: CORR_HL(NSEG),CORR_HR(NSEG)
      DOUBLE PRECISION, INTENT(IN) :: CORR_UL(NSEG),CORR_UR(NSEG)
      DOUBLE PRECISION, INTENT(IN) :: CORR_VL(NSEG),CORR_VR(NSEG)
      DOUBLE PRECISION, INTENT(IN) :: CORR_ZL(NSEG),CORR_ZR(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: WINF(3,*)
      DOUBLE PRECISION, INTENT(INOUT) :: FLUX(NPOIN,3),FLUSORT,FLUENT
      DOUBLE PRECISION, INTENT(INOUT) :: CORR_I(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: CORR_J(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: DT,W(3,NPOIN)
      TYPE(BIEF_OBJ) , INTENT(INOUT) :: FLBOR
      TYPE(BIEF_OBJ) , INTENT(INOUT) :: FLUHTEMP,FLUHBTEMP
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
      CALL HYD_FV(NPOIN,NELEM,NSEG,NUBO,G,W,ZF,VNOIN,
     &            X,Y,ELTSEG,FLUX,IFABOR,HROPT,ICIN,
     &            DT,DTHAUT,FLUHTEMP,NTRAC,NEISEG,CORR_I,CORR_J,
     &            CORR_HL,CORR_HR,CORR_UL,CORR_UR,CORR_VL,
     &            CORR_VR,CORR_ZL,CORR_ZR)
!
      IF(NCSIZE.GT.1)THEN
        CALL PARCOM2(FLUX(:,1),FLUX(:,2),FLUX(:,3),NPOIN,1,2,3,MESH)
      ENDIF
!
      IF(ICIN.EQ.0) THEN
        CALL CDL_ROE(NPTFR,NBOR,LIMPRO,KDIR,KDDL,KNEU,WINF,XNEBOR,
     &               YNEBOR,FLUX,W,G,FLBOR,NPOIN,FLUHBTEMP,NTRAC)
      ELSEIF(ICIN.EQ.1) THEN
        CALL CDL_CIN(NPOIN,NPTFR,NBOR,LIMPRO,XNEBOR,YNEBOR,KDIR,KNEU,G,
     &               HBOR,UBOR,VBOR,W,FLUX,FLUENT,FLUSORT,FLBOR,DTHAUT,
     &               DT,CFLWTD,FLUHBTEMP,NTRAC,MESH)
      ELSE
        CALL CDL_FV(NPOIN,NPTFR,NBOR,LIMPRO,XNEBOR,YNEBOR,W,FLUX,FLUENT,
     &              FLUSORT,FLBOR,EPS,ZF,G,HBOR,UBOR,VBOR,MESH,DT,
     &              DTHAUT,FLUHBTEMP,NTRAC,ICIN)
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
      DT = MIN(DT,TMAX-AT)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
