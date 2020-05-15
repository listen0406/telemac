!                       ******************
                        SUBROUTINE FLUX_FV
!                       ******************
!
     &(W,XNEBOR,YNEBOR,LIMPRO,NUBO,VNOIN,FLUX,FLUSORT,FLUENT,FLBOR,
     & ELTSEG,IFABOR,DT,FLUHBTEMP,FLUHTEMP,LEO,GPRDTIME,NEISEG,CORR_I,
     & CORR_J,CORR_HL,CORR_HR,CORR_UL,CORR_UR,CORR_VL,CORR_VR,CORR_ZL,
     & CORR_ZR,EPS)
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!>@brief    Compute fluxes for finite volume numerical schemes
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param  [in]      CORR_HL    2ND ORDER CORRECTION FOR WATER DEPTH
!>@param  [in]      CORR_HR    2ND ORDER CORRECTION FOR WATER DEPTH
!>@param  [in]      CORR_I     2ND ORDER CORRECTION FOR SLOPE TERM
!>@param  [in]      CORR_J     2ND ORDER CORRECTION FOR SLOPE TERM
!>@param  [in]      CORR_UL    2ND ORDER CORRECTION FOR VELOCITY
!>@param  [in]      CORR_UR    2ND ORDER CORRECTION FOR VELOCITY
!>@param  [in]      CORR_VL    2ND ORDER CORRECTION FOR VELOCITY
!>@param  [in]      CORR_VR    2ND ORDER CORRECTION FOR VELOCITY
!>@param  [in]      CORR_ZL    2ND ORDER CORRECTION FOR BOTTOM
!>@param  [in]      CORR_ZR    2ND ORDER CORRECTION FOR BOTTOM
!>@param  [in]      ELTSEG     SEGMENT NUMBERS PER ELEMENT
!>@param  [in,out]  FLBOR      IN AND OUT WATER MASS FLUX
!>@param  [in,out]  FLUHBOR    BORD FLUX FOR TRACER
!>@param  [in,out]  FLUXT      FLUX FOR TRACER
!>@param  [in,out]  FLUTENT    TRACER FLUX AT THE INLET AND OUTLET
!>@param  [in,out]  FLUTSOR    TRACER FLUX AT THE INLET AND OUTLET
!>@param  [in,out]  FLUX       FLUX
!>@param  [in]      GPRDTIME   TEST TIME STEP BIGGER THAN GRAPHIC OUTPUT
!>@param  [in]      IFABOR     ELEMENTS BEHIND THE EDGES OF A TRIANGLE
!>@param  [in]      LIMPRO     TYPES OF BOUNDARY CONDITION
!>@param  [in]      NEISEG     NEIGHBORS OF SEGMENT (FOR LIMITER)
!>@param  [in]      NUBO       GLOBAL INDICES OF EDGE EXTREMITIES
!>@param  [in]      VNOIN      NORMAL TO THE INTERFACE
!>@param  [in,out]  W          WORKING TABLE CONTAINING H,HU,HV
!>@param  [in]      XNEBOR     NORMAL TO BOUNDARY POINTS
!>@param  [in]      YNEBOR     NORMAL TO BOUNDARY POINTS
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF_DEF
      USE BIEF
      USE DECLARATIONS_TELEMAC2D, ONLY : PTINIG,BNDCIN,NPOIN,NPTFR,
     &                            MESH,NELEM,NSEG,SORDER,NTRAC,HROPT,
     &                            ICIN,LT,GRAV,X,Y,ZF,TMAX,HBOR,UBOR,
     &                            VBOR,AT,CFLWTD
      USE DECLARATIONS_TELEMAC,ONLY: KDIR,KNEU
      USE INTERFACE_TELEMAC2D, EX_FLUX_FV => FLUX_FV
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IMPLICIT NONE
      LOGICAL, INTENT(INOUT) :: LEO
      INTEGER, INTENT(IN) :: LIMPRO(NPTFR,6)
      INTEGER, INTENT(IN) :: NUBO(2,*)
      INTEGER, INTENT(IN) :: ELTSEG(NELEM,3),IFABOR(NELEM,*)
      INTEGER, INTENT(IN) :: NEISEG(2,NSEG)
      DOUBLE PRECISION, INTENT(IN) :: XNEBOR(2*NPTFR),EPS
      DOUBLE PRECISION, INTENT(IN) :: YNEBOR(2*NPTFR),VNOIN(3,*)
      DOUBLE PRECISION, INTENT(IN)    :: GPRDTIME
      DOUBLE PRECISION, INTENT(IN) :: CORR_HL(NSEG),CORR_HR(NSEG)
      DOUBLE PRECISION, INTENT(IN) :: CORR_UL(NSEG),CORR_UR(NSEG)
      DOUBLE PRECISION, INTENT(IN) :: CORR_VL(NSEG),CORR_VR(NSEG)
      DOUBLE PRECISION, INTENT(IN) :: CORR_ZL(NSEG),CORR_ZR(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: FLUX(NPOIN,3),FLUSORT,FLUENT
      DOUBLE PRECISION, INTENT(INOUT) :: CORR_I(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: CORR_J(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: DT,W(3,NPOIN)
      TYPE(BIEF_OBJ) , INTENT(INOUT) :: FLBOR
      TYPE(BIEF_OBJ) , INTENT(INOUT) :: FLUHTEMP,FLUHBTEMP
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      LOGICAL THEEND
      INTEGER IS
      DOUBLE PRECISION RESTE
!
!-----------------------------------------------------------------------
!
      CALL HYD_FV(NUBO,W,VNOIN,ELTSEG,FLUX,IFABOR,FLUHTEMP,NEISEG,
     &            CORR_I,CORR_J,CORR_HL,CORR_HR,CORR_UL,CORR_UR,CORR_VL,
     &            CORR_VR,CORR_ZL,CORR_ZR)
!
      IF(NCSIZE.GT.1)THEN
        CALL PARCOM2(FLUX(:,1),FLUX(:,2),FLUX(:,3),NPOIN,1,2,3,MESH)
      ENDIF
!
      IF((ICIN.EQ.1).AND.(BNDCIN.EQ.1)) THEN
        CALL CDL_CIN(NPOIN,NPTFR,MESH%NBOR%I,LIMPRO,XNEBOR,YNEBOR,KDIR,
     &           KNEU,GRAV,HBOR%R,UBOR%R,VBOR%R,W,FLUX,FLUENT,FLUSORT,
     &           FLBOR,MESH%DTHAUT%R,DT,CFLWTD,FLUHBTEMP,NTRAC,MESH)
      ELSE
        CALL CDL_FV(NPOIN,NPTFR,MESH%NBOR%I,LIMPRO,XNEBOR,YNEBOR,W,FLUX,
     &              FLUENT,FLUSORT,FLBOR,EPS,ZF%R,GRAV,HBOR%R,UBOR%R,
     &              VBOR%R,MESH,DT,MESH%DTHAUT%R,FLUHBTEMP,NTRAC,ICIN)
      ENDIF
!
      IF(SORDER.EQ.2)THEN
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
