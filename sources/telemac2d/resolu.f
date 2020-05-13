!                       *****************
                        SUBROUTINE RESOLU
!                       *****************
!
     & (W,DTN,FLUX,H,U,V,QU,QV,FLUSORT,FLUENT,SMH,MASSES,T,HTN,TN,
     &  MASSOU,FLUTENT,FLUTSOR,DJX,DJY,DX,DY,DSZ,FLBOR,LOGFR,FLUXT,
     &  FLUXT_OLD,FLUHTEMP,FLUHBTEMP,SMTR,DXT,DYT,DJXT,DJYT,T1,T2,T3,T4,
     &  T5,FLUX_OLD,MESH,MASS_RAIN,LEO,YASMO,DT,YASMH)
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
!!    from (2,MESH%NSEG) to (MESH%NSEG,2)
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
!>@param  [in,out]  DSZ        VARIATION OF Z FOR ORDER 2
!>@param  [in,out]  DTN        TIME STEP AT PREVIOUS ITERATION
!>@param  [in,out]  DX         WORKING TABLE
!>@param  [in,out]  DY         WORKING TABLE
!>@param  [in,out]  FLUENT     MASS FLUX INLET FROM TN TO TN+1
!>@param  [in,out]  FLUSORT    MASS FLUX OUTLET FROM TN TO TN+1
!>@param  [in,out]  FLUTENT    FLUX TRACER INLET
!>@param  [in,out]  FLUTSOR    FLUX TRACER OUTLET
!>@param  [in,out]  FLUX       FLUX AT TIME N
!>@param  [in,out]  FLUX_OLD   FLUX AT TIME N-1
!>@param  [in,out]  FLUXT      FLUX FOR TRACER AT TIME N
!>@param  [in,out]  FLUXT_OLD  FLUX FOR TRACER AT TIME N-1
!>@param  [in,out]  H          WATER DEPTH AT TIME N+1
!+                             1:AUDUSSE, 2: NOELLE
!>@param  [in,out]  LOGFR      REFERENCE OF BOUNDARY NODES
!>@param  [in,out]  MASSES     ADDED MASS BY SOURCE TERMS
!>@param  [in,out]  MASSOU     ADDED TRACER MASS BY SOURCE TERM
!>@param  [in,out]  MASS_RAIN  MASS ADDED BY RAIN OR EVAPORATION
!>@param  [in,out]  QU         FLOW COMPONENTS AT TN THEN AT TN+1
!>@param  [in,out]  QV         FLOW COMPONENTS AT TN THEN AT TN+1
!>@param  [in,out]  SMH        SOURCE TERMS FOR CONTINUITY EQUATION
!>@param  [in,out]  SMTR       SOURCE TERMS FOR TRACEUR
!>@param  [in,out]  T          TRACER UPDATED
!>@param  [in,out]  T1         WORKING TABLE
!>@param  [in,out]  T2         WORKING TABLE
!>@param  [in,out]  T3         WORKING TABLE
!>@param  [in,out]  T4         WORKING TABLE
!>@param  [in,out]  T5         WORKING TABLE
!>@param  [in,out]  U          X-VELOCITY COMPONENTS AT TIME N+1
!>@param  [in,out]  V          Y-VELOCITY COMPONENTS AT TIME N+1
!>@param  [in,out]  W          WORKING TABLE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF_DEF
      USE BIEF
      USE INTERFACE_TELEMAC2D, EX_RESOLU => RESOLU
      USE DECLARATIONS_TELEMAC2D, ONLY : AT,LT,BILMAS,CFLWTD,
     &                            FCOR,DIFVIT,DTVARI,FU,FV,GRAV,
     &                            HBOR,HN,HROPT,ITURB,KFROT,
     &                            LIMPRO,LIMTRA,ENTET,MAXSCE,
     &                            MAXTRA,NPOIN,NPTFR,NREJET,ISCE,NTRAC,
     &                            OPTVF,PLUIE,PROPNU,RAIN,
     &                            SPHERI,TBOR,TMAX,UBOR,VBOR,CORIOL,
     &                            ZF,NREG,TNP,PT_IN_POLY,MXPTVS,
     &                            DIFT,GAMMA,TSCE2,DIFNU,HC,NEISEG,
     &                            V2DPAR,ICIN,ILIMHZ,ILIMT,ILIMUV,
     &                            SORDER,TORDER,DTINI,LEOPRD,NELEM
      USE DECLARATIONS_TELEMAC, ONLY : KDDL,KDIR,KNEU
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL, ONLY : P_DMIN
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(INOUT) :: LOGFR(*)
!
      LOGICAL, INTENT(INOUT)    :: LEO,YASMO
      LOGICAL, INTENT(IN)       :: YASMH
      DOUBLE PRECISION, INTENT(INOUT) :: T1(*),T2(*),T3(*),T4(*),T5(*)
      DOUBLE PRECISION, INTENT(INOUT) :: DT,DTN,MASS_RAIN
      DOUBLE PRECISION, INTENT(INOUT) :: W(3,NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: U(NPOIN),V(NPOIN),SMH(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: H(NPOIN),QU(NPOIN),QV(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: FLUX(NPOIN,3),FLUX_OLD(NPOIN,3)
      DOUBLE PRECISION, INTENT(INOUT) :: FLUSORT,FLUENT,MASSES
      DOUBLE PRECISION, INTENT(INOUT) :: FLUTENT(*),FLUTSOR(*)
      DOUBLE PRECISION, INTENT(INOUT) :: MASSOU(*)
      DOUBLE PRECISION, INTENT(INOUT) :: DXT(NPOIN),DYT(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: DJXT(*)
      DOUBLE PRECISION, INTENT(INOUT) :: DJYT(*)
      DOUBLE PRECISION, INTENT(INOUT) :: DJX(3,*)
      DOUBLE PRECISION, INTENT(INOUT) :: DJY(3,*)
      DOUBLE PRECISION, INTENT(INOUT) :: DX(3,NPOIN),DY(3,NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: DSZ(2,*)
!
      TYPE(BIEF_OBJ) , INTENT(INOUT)  :: T,HTN,TN
      TYPE(BIEF_OBJ) , INTENT(INOUT)  :: FLUXT,FLUXT_OLD
      TYPE(BIEF_OBJ) , INTENT(INOUT)  :: FLUHTEMP,FLUHBTEMP,SMTR
      TYPE(BIEF_OBJ) , INTENT(INOUT)  :: FLBOR
      TYPE(BIEF_MESH), INTENT(INOUT)  :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IVIS
      DOUBLE PRECISION BETA,GPRDTIME,CORR_I(MESH%NSEG),CORR_J(MESH%NSEG)
      DOUBLE PRECISION CORR_HL(MESH%NSEG),CORR_HR(MESH%NSEG)
      DOUBLE PRECISION CORR_UL(MESH%NSEG),CORR_VR(MESH%NSEG)
      DOUBLE PRECISION CORR_UR(MESH%NSEG),CORR_VL(MESH%NSEG)
      DOUBLE PRECISION CORR_ZL(MESH%NSEG),CORR_ZR(MESH%NSEG)
!
      DOUBLE PRECISION,PARAMETER:: EPS =  1.D-6
!
!-----------------------------------------------------------------------
!
      CALL INIT_FV(AT,GPRDTIME,LEOPRD,DTINI,OPTVF,ICIN,SORDER,H,U,
     &             V,QU,QV,HN%R,NPOIN,FLUX_OLD,W,IVIS,DIFVIT,ITURB,
     &             MESH%NELMAX,MESH%NSEG,MESH%IKLE%I,MESH%X%R,MESH%Y%R,
     &             LT,NEISEG%I,MXPTVS,NELEM,
     &             CORR_I,CORR_J,CORR_HL,CORR_HR,CORR_UL,CORR_UR,
     &             CORR_VL,CORR_VR,CORR_ZL,CORR_ZR)
!
      IF(NTRAC.GT.0) THEN
        CALL INIT_TRAC(T,TN,HN%R,HTN,NPOIN,NTRAC,MESH%NSEG,NPTFR,SMTR,
     &                 FLUXT,FLUHTEMP,FLUHBTEMP,MASSOU,FLUTENT,FLUTSOR,
     &                 SMH,NREJET,ISCE,TSCE2,MAXSCE,MAXTRA,
     &                 NREG,TNP,PT_IN_POLY,TBOR,FLBOR,DT,AT,MESH,
     &                 V2DPAR%R)
      ENDIF
!
      CALL CALDT(NPOIN,GRAV,HN%R,U,V,MESH%DTHAUT%R,DT,DTN,LT,AT,TMAX,
     &           CFLWTD,ICIN,DTVARI,ENTET,LEO,SORDER,TORDER)
!
      IF(SORDER.EQ.2) THEN
        CALL SECOND_ORDER(LT,NPOIN,MESH%NELMAX,MESH%NSEG,MESH%IKLE%I,
     &                    MESH%NUBO%I,MESH%X%R,MESH%Y%R,
     &                    MESH%SURFAC%R,V2DPAR%R,
     &                    MESH%CMI%R,MESH%JMI%I,ZF%R,MESH%DPX%R,
     &                    MESH%DPY%R,DSZ,BETA,MESH%AIRST%R,T1,T2,T3,T4,
     &                    T5,MESH,LOGFR,MESH%NBOR%I,NPTFR,KDIR,KNEU,
     &                    LIMPRO%I,
     &                    NELEM,W,DJX,DJY,DX,DY,IVIS,PROPNU,FLUX,
     &                    MESH%ELTSEG%I,CFLWTD,DT,GRAV,MESH%VNOIN%R,
     &                    MESH%XNEBOR%R,MESH%YNEBOR%R,MESH%IFABOR%I,
     &                    CORR_I,CORR_J,CORR_HL,CORR_HR,CORR_UL,CORR_UR,
     &                    CORR_VL,CORR_VR,CORR_ZL,CORR_ZR,ILIMHZ,ILIMUV)
      ENDIF
!
      CALL FLUX_FV(NPOIN,EPS,GRAV,W,MESH%XNEBOR%R,MESH%YNEBOR%R,NPTFR,
     &             LIMPRO%I,MESH%NBOR%I,
     &             KDIR,MESH%NUBO%I,MESH%VNOIN%R,FLUX,FLUSORT,FLUENT,
     &             NELEM,MESH%NSEG,
     &             MESH%X%R,MESH%Y%R,ZF%R,KNEU,FLBOR,MESH%ELTSEG%I,
     &             MESH%IFABOR%I,MESH,DT,HBOR%R,UBOR%R,
     &             VBOR%R,SORDER,MESH%DTHAUT%R,CFLWTD,FLUHBTEMP,
     &             FLUHTEMP,NTRAC,
     &             HROPT,ICIN,LEO,LT,TMAX,AT,GPRDTIME,NEISEG%I,
     &             CORR_I,CORR_J,CORR_HL,CORR_HR,CORR_UL,CORR_UR,
     &             CORR_VL,CORR_VR,CORR_ZL,CORR_ZR)
!
      IF(NTRAC.GT.0) THEN
        CALL FLUX_TRAC(NPOIN,MESH%NELMAX,NTRAC,MESH%NSEG,NPTFR,
     &                 MESH%NUBO%I,
     &                 MESH%X%R,MESH%Y%R,V2DPAR%R,MESH%IKLE%I,
     &                 MESH%SURFAC%R,TN,ZF%R,MESH%NBOR%I,TBOR,KDIR,
     &                 KNEU,
     &                 KDDL,LIMTRA%I,FLUTENT,FLUTSOR,SORDER,MESH%CMI%R,
     &                 MESH%JMI%I,
     &                 DJXT,DJYT,DXT,DYT,MESH%DPX%R,MESH%DPY%R,DIFT,
     &                 DIFNU,BETA,DSZ,
     &                 MESH%AIRST%R,H,HC%R,FLUXT,FLUHTEMP,FLUHBTEMP,DT,
     &                 MESH,MESH%ELTSEG%I,MESH%IFABOR%I,MESH%VNOIN%R,
     &                 ILIMT)
      ENDIF
!
      CALL MAJZZ(W,FLUX,FLUX_OLD,V2DPAR%R,DT,NPOIN,SMH,HN%R,QU,QV,LT,
     &           GAMMA,
     &           NPTFR,MESH%NBOR%I,LIMPRO%I,MESH%XNEBOR%R,MESH%YNEBOR%R,
     &           KNEU,GRAV,RAIN,PLUIE%R,
     &           H,EPS,ICIN,NTRAC,T,HTN,FLUXT,FLUXT_OLD,SMTR,TORDER)
!
      CALL SOURCE_MOMENT(NPOIN,GRAV,DT,W,HN%R,QU,QV,KFROT,CORIOL,
     &                   FCOR,SPHERI,MESH%SINLAT,LT,FU,FV,YASMO)
!
      CALL BILAN_FV(BILMAS,MASSES,MASS_RAIN,YASMH,NPOIN,SMH,RAIN,PLUIE,
     &              MESH,DT,H,QU,QV,FLUX,FLUX_OLD,EPS,W,U,V,
     &              NTRAC,T,FLUXT,FLUXT_OLD,SMTR,MASSOU,TN)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
