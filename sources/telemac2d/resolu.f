!                       *****************
                        SUBROUTINE RESOLU
!                       *****************
!
     & (W,NUBO,VNOIN,WINF,AT,DT,DTN,LT,NELEM,NSEG,NPTFR,FLUX,AIRS,
     &  AIRE,X,Y,IKLE,ZF,NPOIN,HN,H,U,V,QU,QV,G,LISTIN,XNEBOR,YNEBOR,
     &  LIMPRO,NBOR,KDIR,KNEU,KDDL,HBOR,UBOR,VBOR,FLUSORT,FLUENT,CFLWTD,
     &  DTVARI,NELMAX,KFROT,NREJET,ISCE,TSCE2,MAXSCE,MAXTRA,YASMH,SMH,
     &  MASSES,NTRAC,T,HTN,TN,TBOR,LIMTRA,MASSOU,FLUTENT,FLUTSOR,DTHAUT,
     &  DPX,DPY,DIFT,DIFNU,DJX,DJY,CMI,
     &  JMI,DIFVIT,ITURB,PROPNU,DX,DY,OPTVF,DSZ,AIRST,FLBOR,LOGFR,
     &  FLUXT,FLUXT_OLD,FLUHTEMP,FLUHBTEMP,SMTR,
     &  HC,TMAX,DXT,DYT,DJXT,DJYT,T1,T2,T3,T4,T5,GAMMA,FLUX_OLD,NVMAX,
     &  NEISEG,ELTSEG,IFABOR,HROPT,MESH,RAIN,PLUIE,MASS_RAIN,BILMAS,
     &  FU,FV,YACORIOL,CORIOLIS,YASMO,SPHERIC,SINLAT,LEO,NREG,
     &  TNP,PT_IN_POLY)
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!>@brief  Solves the Shallow Water Equations system using finite volume
!!        schemes.
!
!>@history  N.GOUTAL; INRIA
!!        22/03/1998
!!
!!   ROE SCHEME (NG); KINETIC SCHEMES (INRIA)
!
!>@history  J-M HERVOUET (LNHE)
!!        05/09/2007
!!
!!   MULTIPLE TRACERS
!
!>@history  N.DURAND (HRW), S.E.BOURBAN (HRW)
!!        13/07/2010
!!        V6P0
!!   Translation of French comments within the FORTRAN sources into
!!   English comments
!
!>@history  N.DURAND (HRW), S.E.BOURBAN (HRW)
!!        21/08/2010
!!        V6P0
!!   Creation of DOXYGEN tags for automated documentation and
!!   cross-referencing of the FORTRAN sources
!
!>@history  R. ATA (EDF-LNHE)
!!        03/15/2011
!!        V6P1
!!    CHANGE EXPLICIT EULER BY NEWMARK SCHEME
!!    ADD TCHAMEN AND ZOKAGOA FLUXES
!
!>@history  R. ATA (EDF-LNHE)
!!        07/15/2012
!!        V6P2
!!     ADD HLLC AND WAF FLUXES
!
!>@history  R. ATA (EDF-LNHE)
!!
!!        01/07/2013
!!        V6P3
!!      adaptation with the new data structure (common with FEM)
!!      remove unused variables
!!      parallel version
!
!>@history  R. ATA
!!        28/01/2014
!!        V7P0
!!    change diemensions of CMI
!!    from (2,nseg) to (nseg,2)
!
!>@history S.PAVAN
!!        02/05/2014
!!        V7P0
!!    Initialization of flux_old
!!    for kinetic schemes
!
!>@history R. ATA (EDF R&D-LNHE)
!!        20/06/2014
!!        V7P0
!!    change winf values which are directly
!!    obtained by bord
!!    add parcom_bord after cdl routines
!!    change cdl routines to exactly impose boundary conditions
!!    initiliaze QU,QV and Hn
!!
!>@history R. ATA (EDF R&D-LNHE)
!!        20/01/2015
!!        V7P0
!!    correction for parallelization
!!    parcom_bord removed and parcom placed
!!    after cdl of each scheme
!
!>@history  R. ATA
!!        25/12/2016
!!        V7P2
!!    include rain and evaporation
!
!>@history  J,RIEHME (ADJOINTWARE)
!!        November 2016
!!        V7P2
!!     Replaced EXTERNAL statements to parallel functions / subroutines
!!     by the INTERFACE_PARALLEL
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param  [in]      AIRE       ELEMENT AREA
!>@param  [in]      AIRS       CELL AREA
!>@param  [in]      AIRST      AREA OF SUB-TRIANGLES(SECOND ORDER)
!>@param  [in]      AT         TIME
!>@param  [in]      DT         TIME STEP
!>@param  [in]      LT         NUMBER OF THE STEP
!>@param  [in]      BILMAS     LOGICAL FOR MASS BALANCE INFORMATION
!>@param  [in]      CFLWTD     WANTED CFL NUMBER
!>@param  [in]      CMI        COORDINATES OF MIDDLE PONTS OF EDGES
!>@param  [in]      CORIOLIS   CORIOLIS COEFFICIENT
!>@param  [in]      DIFVIT     LOGICAL: DIFFUSION FOR VELOCITY OR NOT
!>@param  [in,out]  DSZ        VARIATION OF Z FOR ORDER 2
!>@param  [in]      DTHAUT     CHARACTERISTIC LENGTH (DX) USED FOR CFL
!>@param  [in]      DTVARI     DT VARIALE OR NOT
!>@param  [in]      DTN        TIME STEP AT PREVIOUS ITERATION
!>@param  [in,out]  DX         WORKING TABLE
!>@param  [in,out]  DY         WORKING TABLE
!>@param  [in,out]  FLUENT     MASS FLUX INLET FROM TN TO TN+1
!>@param  [in,out]  FLUSORT    MASS FLUX OUTLET FROM TN TO TN+1
!>@param  [in,out]  FLUTENT    FLUX TRACER INLET
!>@param  [in,out]  FLUTSOR    FLUX TRACER OUTLET
!>@param  [in,out]  FLUX       FLUX AT TIME N
!>@param  [in,out]  FLUX_OLD   FLUX AT TIME N-1
!>@param  [in,out]  FLUXT      FLUX FOR TRACER AT TIME N
!>@param  [in]      FLUXT_OLD  FLUX FOR TRACER AT TIME N-1
!>@param  [in]      FU         SOURCE TERMS FOR MOMENTUM ON X
!>@param  [in]      FV         SOURCE TERMS FOR MOMENTUM ON Y
!>@param  [in]      G          GRAVITY
!>@param  [in,out]  H          WATER DEPTH AT TIME N+1
!>@param  [in]      HBOR       IMPOSED VALUE FOR H
!>@param  [in,out]  HC         H RECONSTRUCTED (ORDER 2) CORRECTED
!>@param  [in]      HN         WATER DEPTH AT TIME N
!>@param  [in]      HROPT      OPTION FOR HYDROSTATIC RECONSTRUCTION:
!!                             1:AUDUSSE, 2: NOELLE
!>@param  [in]      IKLE       INDICES OF NODES FOR TRIANGLE
!>@param  [in]      ITURB      MODEL OF TURBULENCE  1 : LAMINAIRE
!>@param  [in]      JMI        NUMBER OF THE TRIANGLE IN WHICH IS LOCATED
!!                             THE MIDPOINT OF THE INTERFACE
!>@param  [in]      KDDL       CONVENTION FOR FREE POINTS (BC)
!>@param  [in]      KDIR       CONVENTION FOR DIRICHLET POINTS
!>@param  [in]      KFROT      BED FRICTION LAW
!>@param  [in]      KNEU       CONVENTION NEUMANN POINTS
!>@param  [in]      LIMPRO     TYPES OF BOUNDARY CONDITION
!>@param  [in]      LIMTRA     TYPES OF BOUNDARY CONDITION FOR TRACER
!>@param  [in]      LISTIN     IF YES, PRINT MESSAGES AT LISTING.
!>@param  [in,out]  LOGFR      REFERENCE OF BOUNDARY NODES
!>@param  [in]      LT         NUMBER OF TIME STEP
!>@param  [in,out]  MASSES     ADDED MASS BY SOURCE TERMS
!>@param  [in,out]  MASSOU     ADDED TRACER MASS BY SOURCE TERM
!>@param  [in]      MAXSCE     MAXIMUM NUMBER OF SOURCES
!>@param  [in]      MAXTRA     MAXIMUM NUMBER OF TRACERS
!>@param  [in]      MVMAX      MAX NUMBER OF NEIGHBOR FOR A NODE
!>@param  [in,out]  MASS_RAIN  MASS ADDED BY RAIN OR EVAPORATION
!>@param  [in]      NBOR       GLOBAL INDICES FOR BORD NODES
!>@param  [in]      NB_NEIGHB  NUMBER OF NEIGHBORING SUBDOMAINS
!>@param  [in]      NEISEG     NEIGHBORS OF SEGMENT (FOR LIMITER)
!>@param  [in]      NELEM      NUMBER OF ELEMENTS
!>@param  [in]      NELMAX     MAXIMUM NUMBER OF ELEMENTS
!>@param  [in]      NIT        TOTAL NUMBER OF TIME STEPS
!>@param  [in]      NPOIN      TOTAL NUMBER OF NODES
!>@param  [in]      NPTFR      TOTAL NUMBER OF BOUNDARY NODES
!>@param  [in]      NREJET     NUMBER OF SOURCE/SINK
!>@param  [in]      ISCE       GLOBAL INDICES OF SOURCE POINTS
!>@param  [in]      NSEG       NUMBER OF EDGES
!>@param  [in]      NTRAC      NUMBER OF TRACERS
!>@param  [in]      NUBO       GLOBAL INDICES OF EDGE EXTREMITIES
!>@param  [in]      OPTVF      OPTION OF THE SCHEME
!!                             0:ROE, 1:KINETIC ORDER 1,2:KINETIC ORDER2
!!                             3:ZOKAGOA, 4:TCHAMEN,4:HLLC,5:WAF
!>@param  [in]      PLUIE      RAIN
!>@param  [in]      PROPNU     COEFFICIENT OF MOLECULAR DIFFUSION
!>@param  [in,out]  QU         FLOW COMPONENTS AT TN THEN AT TN+1
!>@param  [in,out]  QV         FLOW COMPONENTS AT TN THEN AT TN+1
!>@param  [in]      RAIN       IF YES TAKE RAIN INTO ACCOUNT
!>@param  [in,out]  SMH        SOURCE TERMS FOR CONTINUITY EQUATION
!>@param  [in]      SINLAT     SINUS OF LATITUDE (SPHERICAL COORDINATES)
!>@param  [in]      SPHERIC    IF TRUE : SPHERICAL COORDINATES
!>@param  [in,out]  SMTR       SOURCE TERMS FOR TRACEUR
!>@param  [in,out]  T          TRACER UPDATED
!>@param  [in,out]  T1         WORKING TABLE
!>@param  [in,out]  T2         WORKING TABLE
!>@param  [in,out]  T3         WORKING TABLE
!>@param  [in,out]  T4         WORKING TABLE
!>@param  [in,out]  T5         WORKING TABLE
!>@param  [in]      TBOR       BC FOR T
!>@param  [in]      TMAX       FINAL TIME
!>@param  [in,out]  U          X-VELOCITY COMPONENTS AT TIME N+1
!>@param  [in,out]  V          Y-VELOCITY COMPONENTS AT TIME N+1
!>@param  [in]      UBOR       IMPOSED VALUES FOR U
!>@param  [in]      VBOR       IMPOSED VALUES FOR V
!>@param  [in]      VNOIN      NORMAL TO THE INTERFACE
!!                             (2 FIRS COMPOSANTES) AND
!!                             SEGMENT LENGTH (3RD COMPONENT)
!>@param  [in,out]  W          WORKING TABLE
!>@param  [in]      WINF       BOUNDARY CONDITIONS COMPUTED BY BORD
!>@param  [in]      X,Y        COORDINATES FOR MESH NODES
!>@param  [in]      XNEBOR     NORMAL TO BOUNDARY POINTS
!>@param  [in]      YNEBOR     NORMAL TO BOUNDARY POINTS
!>@param  [in]      YACORIOL   LOGIC: IF YES CONSIDER CORIOLIS FORCE
!>@param  [in]      YASMH      LOGICAL: TO TAKE INTO ACCOUNT SMH
!>@param  [in]      YASMO      LOGICAL: TO TAKE INTO ACCOUNT FU AND FV
!>@param  [in]      ZF         BED TOPOGRAPHY (BATHYMETRY)
!>@param  [in]      NREG       NUMBER OF SOURCE REGIONS
!>@param  [in]      TNP        NUMBER OF MESH POINTS CONTAINED
!!                             IN SOURCE REGIONS
!>@param  [in]      PT_IN_POLY NUMBERS OF NODES CONTAINED IN
!!                             THE SOURCE REGIONS
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF_DEF
      USE BIEF
      USE INTERFACE_TELEMAC2D, EX_RESOLU => RESOLU
      USE DECLARATIONS_TELEMAC2D, ONLY:DTINI,LEOPRD,ICIN,SORDER,TORDER,
     &                                 ILIMHZ,ILIMUV,ILIMT
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL, ONLY : P_DMIN
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NELEM,NPOIN,NSEG,NPTFR,LT,NREJET
      INTEGER, INTENT(IN) :: MAXSCE,MAXTRA,NVMAX,HROPT
      INTEGER, INTENT(IN) :: OPTVF,JMI(*)
      INTEGER, INTENT(IN) :: KDIR,KNEU,KDDL,ITURB,NELMAX,KFROT,NTRAC
      INTEGER, INTENT(IN) :: NUBO(2,*),LIMPRO(NPTFR,6),NBOR(NPTFR)
      INTEGER, INTENT(IN) :: LIMTRA(NPTFR,6)
      INTEGER, INTENT(IN) :: IKLE(NELMAX,3), ISCE(NREJET)
      INTEGER, INTENT(INOUT) :: LOGFR(*),NEISEG(2,NSEG)
      INTEGER, INTENT(IN)    :: ELTSEG(NELEM,3)
      INTEGER,  INTENT(IN)   :: IFABOR(NELEM,*)
      INTEGER, INTENT(IN)    :: NREG
      INTEGER, INTENT(IN)    :: TNP(NREG)
      INTEGER, INTENT(IN)    :: PT_IN_POLY(MAXSCE,*)
!
      LOGICAL, INTENT(IN) :: LISTIN,DTVARI,YASMH,DIFVIT,RAIN,BILMAS
      LOGICAL, INTENT(IN) :: YACORIOL,SPHERIC,DIFT
      LOGICAL, INTENT(INOUT)    :: YASMO,LEO
      DOUBLE PRECISION, INTENT(INOUT) :: T1(*),T2(*),T3(*),T4(*),T5(*)
      DOUBLE PRECISION, INTENT(IN)    :: XNEBOR(2*NPTFR),YNEBOR(2*NPTFR)
      DOUBLE PRECISION, INTENT(INOUT) :: DT,DTN,MASS_RAIN
      DOUBLE PRECISION, INTENT(IN)    :: AT,VNOIN(3,*),GAMMA,HN(NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: TSCE2(MAXSCE,MAXTRA)
      DOUBLE PRECISION, INTENT(INOUT) :: W(3,NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: AIRE(NELEM),DTHAUT(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: HBOR(NPTFR),UBOR(NPTFR)
      DOUBLE PRECISION, INTENT(INOUT) :: VBOR(NPTFR)
      DOUBLE PRECISION, INTENT(IN)    :: ZF(NPOIN),CORIOLIS
      DOUBLE PRECISION, INTENT(INOUT) :: U(NPOIN),V(NPOIN),SMH(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: H(NPOIN),QU(NPOIN),QV(NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: DPX(3,NELMAX),DPY(3,NELMAX)
      DOUBLE PRECISION, INTENT(INOUT) :: WINF(3,*)
      DOUBLE PRECISION, INTENT(IN)    :: X(NPOIN),Y(NPOIN),AIRS(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: FLUX(NPOIN,3),FLUX_OLD(NPOIN,3)
      DOUBLE PRECISION, INTENT(INOUT) :: FLUSORT,FLUENT,MASSES
      DOUBLE PRECISION, INTENT(INOUT) :: FLUTENT(*),FLUTSOR(*)
      DOUBLE PRECISION, INTENT(INOUT) :: MASSOU(*)
      DOUBLE PRECISION, INTENT(IN)    :: G,CFLWTD,AIRST(2,NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: CMI(NSEG,2)
      DOUBLE PRECISION, INTENT(IN)    :: PROPNU,TMAX,DIFNU
      DOUBLE PRECISION, INTENT(INOUT) :: DXT(NPOIN),DYT(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: DJXT(NELMAX),DJYT(NELMAX)
      DOUBLE PRECISION, INTENT(INOUT) :: DJX(3,NELMAX),DJY(3,NELMAX)
      DOUBLE PRECISION, INTENT(INOUT) :: DX(3,NPOIN),DY(3,NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: DSZ(2,NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: HC(2,NSEG)
!
      TYPE(BIEF_OBJ) , INTENT(IN)     :: TBOR,TN,PLUIE,FU,FV
      TYPE(BIEF_OBJ) , INTENT(IN)     :: SINLAT
      TYPE(BIEF_OBJ) , INTENT(INOUT)  :: T,HTN
      TYPE(BIEF_OBJ) , INTENT(INOUT)  :: FLUXT,FLUXT_OLD
      TYPE(BIEF_OBJ) , INTENT(INOUT)  :: FLUHTEMP,FLUHBTEMP,SMTR
      TYPE(BIEF_OBJ) , INTENT(INOUT)  :: FLBOR
      TYPE(BIEF_MESH), INTENT(INOUT)  :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IVIS
      DOUBLE PRECISION BETA,GPRDTIME,CORR_I(NSEG),CORR_J(NSEG)
      DOUBLE PRECISION CORR_HL(NSEG),CORR_HR(NSEG),CORR_UL(NSEG)
      DOUBLE PRECISION CORR_UR(NSEG),CORR_VL(NSEG),CORR_VR(NSEG)
      DOUBLE PRECISION CORR_ZL(NSEG),CORR_ZR(NSEG)
!
      DOUBLE PRECISION,PARAMETER:: EPS =  1.D-6
!
!-----------------------------------------------------------------------
!
      CALL INIT_FV(AT,GPRDTIME,LEOPRD,DTINI,OPTVF,ICIN,SORDER,WINF,H,U,
     &             V,QU,QV,HN,NPOIN,FLUX_OLD,W,IVIS,DIFVIT,ITURB,NELMAX,
     &             NSEG,IKLE,X,Y,NPTFR,LT,NEISEG,NVMAX,NELEM,NBOR,
     &             CORR_I,CORR_J,CORR_HL,CORR_HR,CORR_UL,CORR_UR,
     &             CORR_VL,CORR_VR,CORR_ZL,CORR_ZR)
!
      IF(NTRAC.GT.0) THEN
        CALL INIT_TRAC(T,TN,HN,HTN,NPOIN,NTRAC,NSEG,NPTFR,SMTR,
     &                 FLUXT,FLUHTEMP,FLUHBTEMP,MASSOU,FLUTENT,FLUTSOR,
     &                 SMH,NREJET,ISCE,TSCE2,MAXSCE,MAXTRA,
     &                 NREG,TNP,PT_IN_POLY,TBOR,U,V,FLBOR)
      ENDIF
!
      CALL CALDT(NPOIN,G,HN,U,V,DTHAUT,DT,DTN,LT,AT,TMAX,CFLWTD,
     &           ICIN,DTVARI,LISTIN,LEO,SORDER,TORDER)
!
      IF(SORDER.EQ.2) THEN
        CALL SECOND_ORDER(LT,NPOIN,NELMAX,NSEG,IKLE,NUBO,X,Y,AIRE,AIRS,
     &                    CMI,JMI,ZF,DPX,DPY,DSZ,BETA,AIRST,T1,T2,T3,T4,
     &                    T5,MESH,LOGFR,NBOR,NPTFR,KDIR,KNEU,LIMPRO,
     &                    NELEM,W,DJX,DJY,DX,DY,IVIS,PROPNU,FLUX,
     &                    ELTSEG,CFLWTD,DT,G,VNOIN,XNEBOR,YNEBOR,IFABOR,
     &                    CORR_I,CORR_J,CORR_HL,CORR_HR,CORR_UL,CORR_UR,
     &                    CORR_VL,CORR_VR,CORR_ZL,CORR_ZR,ILIMHZ,ILIMUV)
      ENDIF
!
      CALL FLUX_FV(WINF,NPOIN,EPS,G,W,XNEBOR,YNEBOR,NPTFR,LIMPRO,NBOR,
     &             KDIR,KDDL,NUBO,VNOIN,FLUX,FLUSORT,FLUENT,NELEM,NSEG,
     &             X,Y,ZF,KNEU,FLBOR,ELTSEG,IFABOR,MESH,DT,HBOR,UBOR,
     &             VBOR,SORDER,DTHAUT,CFLWTD,FLUHBTEMP,FLUHTEMP,NTRAC,
     &             HROPT,ICIN,LEO,LT,TMAX,AT,GPRDTIME,NEISEG,
     &             CORR_I,CORR_J,CORR_HL,CORR_HR,CORR_UL,CORR_UR,
     &             CORR_VL,CORR_VR,CORR_ZL,CORR_ZR)
!
      IF(NTRAC.GT.0) THEN
        CALL FLUX_TRAC(NPOIN,NELMAX,NTRAC,NSEG,NPTFR,NUBO,
     &                 X,Y,AIRS,IKLE,AIRE,TN,ZF,NBOR,TBOR,KDIR,KNEU,
     &                 KDDL,LIMTRA,FLUTENT,FLUTSOR,SORDER,CMI,JMI,
     &                 DJXT,DJYT,DXT,DYT,DPX,DPY,DIFT,DIFNU,BETA,DSZ,
     &                 AIRST,H,HC,FLUXT,FLUHTEMP,FLUHBTEMP,DT,
     &                 MESH,ELTSEG,IFABOR,VNOIN,ILIMT)
      ENDIF
!
      CALL MAJZZ(W,FLUX,FLUX_OLD,AIRS,DT,NPOIN,SMH,HN,QU,QV,LT,GAMMA,
     &           NPTFR,NBOR,LIMPRO,XNEBOR,YNEBOR,KNEU,G,RAIN,PLUIE%R,
     &           H,EPS,ICIN,NTRAC,T,HTN,FLUXT,FLUXT_OLD,SMTR,TORDER)
!
      CALL SOURCE_MOMENT(NPOIN,G,DT,W,HN,QU,QV,KFROT,YACORIOL,
     &                   CORIOLIS,SPHERIC,SINLAT,LT,FU,FV,YASMO)
!
      CALL BILAN_FV(BILMAS,MASSES,MASS_RAIN,YASMH,NPOIN,SMH,RAIN,PLUIE,
     &              MESH,DT,H,QU,QV,FLUX,FLUX_OLD,EPS,W,U,V,
     &              NTRAC,T,FLUXT,FLUXT_OLD,SMTR,MASSOU)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
