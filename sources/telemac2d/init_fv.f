!                       ******************
                        SUBROUTINE INIT_FV
!                       ******************
!
     & (AT,GPRDTIME,LEOPRD,DTINI,OPTVF,ICIN,NORDRE,WINF,H,U,V,QU,QV,HN,
     &  NPOIN,FLUX_OLD,W,IVIS,DIFVIT,ITURB,NELMAX,NSEG,IKLE,X,Y,NPTFR,
     &  LT,NEISEG,NVMAX,NELEM,NBOR,CORR_I,CORR_J,CORR_HL,CORR_HR,
     &  CORR_UL,CORR_UR,CORR_VL,CORR_VR,CORR_ZL,CORR_ZR)
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!>@brief    Initializes variables for finite volume computation
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param  [in]      AT        ACTUAL TIME
!>@param  [in,out]  CORR_HL   2ND ORDER CORRECTION FOR WATER DETPH
!>@param  [in,out]  CORR_HR   2ND ORDER CORRECTION FOR WATER DEPTH
!>@param  [in,out]  CORR_I    2ND ORDER CORRECTION FOR SLOPE SOURCE TERM
!>@param  [in,out]  CORR_J    2ND ORDER CORRECTION FOR SLOPE SOURCE TERM
!>@param  [in,out]  CORR_UL   2ND ORDER CORRECTION FOR VELOCITY
!>@param  [in,out]  CORR_UR   2ND ORDER CORRECTION FOR VELOCITY
!>@param  [in,out]  CORR_VL   2ND ORDER CORRECTION FOR VELOCITY
!>@param  [in,out]  CORR_VR   2ND ORDER CORRECTION FOR VELOCITY
!>@param  [in,out]  CORR_ZL   2ND ORDER CORRECTION FOR BOTTOM
!>@param  [in,out]  CORR_ZR   2ND ORDER CORRECTION FOR BOTTOM
!>@param  [in]      DIFVIT    LOGICAL: DIFFUSION FOR VELOCITY OR NOT
!>@param  [in]      DTINI     INITIAL TIME STEP
!>@param  [in]      FLUX_OLD  FLUX AT TN
!>@param  [in]      GPRDTIME  TEST TIME STEP BIGGER THAN GRAPHIC OUTPUT
!>@param  [in]      H         WATER DEPTH AT TIME N+1
!>@param  [in]      HN        WATER DEPTH AT TIME N
!>@param  [in,out]  ICIN      WHICH SCHEME
!>@param  [in]      IKLE      INDICES OF NODES FOR TRIANGLE
!>@param  [in]      ITURB     MODEL OF TURBULENCE  1 : LAMINAIRE
!>@param  [in]      IVIS      OPTION FOR THE DIFFUSION OF VELOCITIES
!>@param  [in]      LEOPRD    GRAPHIC PRINTOUT PERIOD
!>@param  [in]      LT        NUMBER OF TIME STEP
!>@param  [in]      NBOR      GLOBAL INDICES FOR BORD NODES
!>@param  [in]      NEISEG    NEIGHBORS OF SEGMENT (FOR LIMITER)
!>@param  [in]      NELEM     NUMBER OF ELEMENTS
!>@param  [in]      NELMAX    MAXIMUM NUMBER OF ELEMENTS
!>@param  [in]      NORDRE    SCHEME ORDER
!>@param  [in]      NPOIN     TOTAL NUMBER OF NODES
!>@param  [in]      NPTFR     TOTAL NUMBER OF BOUNDARY NODES
!>@param  [in]      NSEG      NUMBER OF EDGES
!>@param  [in]      NVMAX     MAX NUMBER OF NEIGHBOR FOR A NODE
!>@param  [in]      OPTVF     OPTION OF THE SCHEME
!>@param  [in]      QU        FLOW COMPONENTS AT TIME N
!>@param  [in]      QV        FLOW COMPONENTS AT TIME N
!>@param  [in]      U         VELOCITY COMPONENTS AT TIME N
!>@param  [in]      V         VELOCITY COMPONENTS AT TIME N
!>@param  [in,out]  W         WORKING TABLE
!>@param  [in]      WINF      BOUNDARY CONDITIONS COMPUTED BY BORD
!>@param  [in]      X         COORDINATES FOR MESH NODES
!>@param  [in]      Y         COORDINATES FOR MESH NODES
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IMPLICIT NONE
      LOGICAL, INTENT(IN) :: DIFVIT
      INTEGER, INTENT(IN) :: LEOPRD,OPTVF,NPOIN,ITURB,NELMAX,NSEG
      INTEGER, INTENT(IN) :: IKLE(NELMAX,3),NELEM
      INTEGER, INTENT(IN) :: NPTFR,LT,NVMAX
      INTEGER, INTENT(IN) :: NBOR(NPTFR)
      INTEGER, INTENT(INOUT) :: ICIN,NORDRE,IVIS,NEISEG(2,NSEG)
      DOUBLE PRECISION, INTENT(IN) :: DTINI,H(NPOIN),U(NPOIN),V(NPOIN)
      DOUBLE PRECISION, INTENT(IN) :: HN(NPOIN),X(NPOIN),Y(NPOIN),AT
      DOUBLE PRECISION, INTENT(INOUT) :: GPRDTIME,WINF(3,*)
      DOUBLE PRECISION, INTENT(INOUT) :: QU(NPOIN),QV(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: FLUX_OLD(NPOIN,3),W(3,NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: CORR_I(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: CORR_J(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: CORR_HL(NSEG),CORR_HR(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: CORR_UL(NSEG),CORR_UR(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: CORR_VL(NSEG),CORR_VR(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: CORR_ZL(NSEG),CORR_ZR(NSEG)
!
      INTEGER :: I,K,ITRAC
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      GPRDTIME=LEOPRD*DTINI
!
      IF(LT.EQ.1) THEN
        IF(OPTVF.EQ.0) THEN
          ICIN = 0
          NORDRE = 1
        ELSEIF(OPTVF.EQ.1) THEN
          ICIN = 1
          NORDRE = 1
        ELSEIF(OPTVF.EQ.2) THEN
          ICIN = 1
          NORDRE = 2
        ELSEIF(OPTVF.EQ.3) THEN
          ICIN = 2
          NORDRE=1
        ELSEIF(OPTVF.EQ.4) THEN
          ICIN = 3
          NORDRE = 1
        ELSEIF(OPTVF.EQ.5) THEN
          ICIN = 4
          NORDRE = 1
        ELSEIF(OPTVF.EQ.6) THEN
          ICIN = 5
          NORDRE = 1
        ELSE
          WRITE(LU,*) 'UNKNOWN SCHEME: ',OPTVF
          CALL PLANTE(1)
          STOP
        ENDIF
      ENDIF
!
!     ==================================================================
!     VALUES COMPUTED BY BORD
!     ==================================================================
!
      DO K=1,NPTFR
        WINF(1,K) =  H(NBOR(K))
        WINF(2,K) =  H(NBOR(K))*U(NBOR(K))
        WINF(3,K) =  H(NBOR(K))*V(NBOR(K))
      ENDDO
!
!     ==================================================================
!     INITIALIZE QU AND QV AND FLUX_OLD
!     ==================================================================
!
      IF(LT.EQ.1) THEN
        CALL OV('X=YZ    ', X=QU, Y=HN, Z=U, DIM1=NPOIN)
        CALL OV('X=YZ    ', X=QV, Y=HN, Z=V, DIM1=NPOIN)
        DO I=1,NPOIN
          FLUX_OLD(I,1) = 0.0D0
          FLUX_OLD(I,2) = 0.0D0
          FLUX_OLD(I,3) = 0.0D0
        ENDDO
      ENDIF
!
!     ==================================================================
!     LISTING FOR 1ST TIME STEP
!     ==================================================================
!
      IF(LT.EQ.1) CALL ENTETE(1,AT,LT,ICIN,NORDRE)
!
!     ==================================================================
!     CORRECTION FOR SECOND ORDER
!     ==================================================================
!
      DO I=1,NSEG
        CORR_I(I) = 0.D0
        CORR_J(I) = 0.D0
        CORR_HL(I) = 0.D0
        CORR_HR(I) = 0.D0
        CORR_UL(I) = 0.D0
        CORR_UR(I) = 0.D0
        CORR_VL(I) = 0.D0
        CORR_VR(I) = 0.D0
        CORR_ZL(I) = 0.D0
        CORR_ZR(I) = 0.D0
      ENDDO
!
!     ==================================================================
!     SAVE STATE VARIABLES INTO W
!     ==================================================================
!
      DO I=1,NPOIN
        W(1,I)= HN(I)
        W(2,I)= QU(I)
        W(3,I)= QV(I)
      ENDDO ! I
!
!     ==================================================================
!     INITIALIZATION FOR DIFFUSION
!     ==================================================================
!
      IVIS=0
      IF(DIFVIT.AND.ITURB.EQ.1) IVIS=1
!
      IF(ICIN.EQ.5) THEN
!
!     ==================================================================
!     INITIALIZATION FOR TRACERS
!     ==================================================================
!     TODO
!
!     ==================================================================
!     WAF SCHEME - INIT FOR NEISEG
!     ==================================================================
!
        IF(LT.EQ.1) THEN
!
          DO I=1,NSEG
            NEISEG(1,I) = 0
            NEISEG(2,I) = 0
          ENDDO
          CALL SEG_NEIGHBORS
     &        (X,Y,IKLE,NPOIN,NVMAX,NELEM,NELMAX,NSEG,NEISEG)
        ENDIF
!
      ENDIF
!
!-----------------------------------------------------------------------
!
!
      RETURN
      END
!
