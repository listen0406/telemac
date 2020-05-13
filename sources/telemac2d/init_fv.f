!                       ******************
                        SUBROUTINE INIT_FV
!                       ******************
!
     & (GPRDTIME,ICIN,QU,QV,FLUX_OLD,W,IVIS,NEISEG,CORR_I,CORR_J,
     &  CORR_HL,CORR_HR,CORR_UL,CORR_UR,CORR_VL,CORR_VR,CORR_ZL,CORR_ZR)
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!>@brief    Initializes variables for finite volume computation
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param  [in,out]  CORR_HL   2ND ORDER CORRECTION FOR WATER DEPTH
!>@param  [in,out]  CORR_HR   2ND ORDER CORRECTION FOR WATER DEPTH
!>@param  [in,out]  CORR_I    2ND ORDER CORRECTION FOR SLOPE SOURCE TERM
!>@param  [in,out]  CORR_J    2ND ORDER CORRECTION FOR SLOPE SOURCE TERM
!>@param  [in,out]  CORR_UL   2ND ORDER CORRECTION FOR VELOCITY
!>@param  [in,out]  CORR_UR   2ND ORDER CORRECTION FOR VELOCITY
!>@param  [in,out]  CORR_VL   2ND ORDER CORRECTION FOR VELOCITY
!>@param  [in,out]  CORR_VR   2ND ORDER CORRECTION FOR VELOCITY
!>@param  [in,out]  CORR_ZL   2ND ORDER CORRECTION FOR BOTTOM
!>@param  [in,out]  CORR_ZR   2ND ORDER CORRECTION FOR BOTTOM
!>@param  [in,out]  FLUX_OLD  FLUX AT TN
!>@param  [in,out]  GPRDTIME  TEST TIME STEP BIGGER THAN GRAPHIC OUTPUT
!>@param  [in,out]  ICIN      WHICH SCHEME
!>@param  [in,out]  IVIS      OPTION FOR THE DIFFUSION OF VELOCITIES
!>@param  [in,out]  NEISEG    NEIGHBORS OF SEGMENT (FOR LIMITER)
!>@param  [in,out]  QU        FLOW COMPONENTS AT TIME N
!>@param  [in,out]  QV        FLOW COMPONENTS AT TIME N
!>@param  [in,out]  W         WORKING TABLE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE INTERFACE_TELEMAC2D, EX_INIT_FV => INIT_FV
      USE DECLARATIONS_TELEMAC2D, ONLY: DIFVIT,LEOPRD,OPTVF,NPOIN,ITURB,
     &                            NELMAX,IKLE,NELEM,DTINI,U,V,HN,X,Y,
     &                            AT,LT,SORDER,MXPTVS,NSEG
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IMPLICIT NONE
      INTEGER, INTENT(INOUT) :: ICIN,IVIS,NEISEG(2,NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: GPRDTIME
      DOUBLE PRECISION, INTENT(INOUT) :: QU(NPOIN),QV(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: FLUX_OLD(NPOIN,3),W(3,NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: CORR_I(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: CORR_J(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: CORR_HL(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: CORR_HR(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: CORR_UL(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: CORR_UR(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: CORR_VL(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: CORR_VR(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: CORR_ZL(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: CORR_ZR(NSEG)
!
      INTEGER I
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      GPRDTIME=LEOPRD*DTINI
!
      IF(LT.EQ.1) THEN

        IF(OPTVF.EQ.0) THEN
          ICIN = 0
        ELSEIF(OPTVF.EQ.1) THEN
          ICIN = 1
        ELSEIF(OPTVF.EQ.2) THEN
          ICIN = 1
        ELSEIF(OPTVF.EQ.3) THEN
          ICIN = 2
        ELSEIF(OPTVF.EQ.4) THEN
          ICIN = 3
        ELSEIF(OPTVF.EQ.5) THEN
          ICIN = 4
        ELSEIF(OPTVF.EQ.6) THEN
          ICIN = 5
        ELSE
          WRITE(LU,*) 'UNKNOWN SCHEME: ',OPTVF
          CALL PLANTE(1)
          STOP
        ENDIF

        IF (ICIN.EQ.0.OR.ICIN.EQ.2..OR.ICIN.EQ.3..OR.ICIN.EQ.5.) THEN
          IF (SORDER.EQ.2) THEN
            WRITE(LU,*) 'SECOND ORDER IN SPACE NOT AVAILABLE ...'
            WRITE(LU,*) '... FOR SCHEME ',OPTVF
            CALL PLANTE(1)
            STOP
          ENDIF
        ENDIF

      ENDIF
!
!     ==================================================================
!     INITIALIZE QU AND QV AND FLUX_OLD
!     ==================================================================
!
      IF(LT.EQ.1) THEN
        CALL OV('X=YZ    ', X=QU, Y=HN%R, Z=U%R, DIM1=NPOIN)
        CALL OV('X=YZ    ', X=QV, Y=HN%R, Z=V%R, DIM1=NPOIN)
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
      IF(LT.EQ.1) CALL ENTETE(1,AT,LT,ICIN,SORDER)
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
        W(1,I)= HN%R(I)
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
!     ==================================================================
!     WAF SCHEME - INIT FOR NEISEG
!     ==================================================================
!
      IF(ICIN.EQ.5) THEN
        IF(LT.EQ.1) THEN
!
          DO I=1,NSEG
            NEISEG(1,I) = 0
            NEISEG(2,I) = 0
          ENDDO
          CALL SEG_NEIGHBORS
     &        (X,Y,IKLE%I,NPOIN,MXPTVS,NELEM,NELMAX,NSEG,NEISEG)
        ENDIF
      ENDIF
!
!-----------------------------------------------------------------------
!
!
      RETURN
      END
!
