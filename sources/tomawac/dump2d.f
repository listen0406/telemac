!> @brief WRITES OUT WAVE, WIND, CURRENT, BATHYMETRY, ...
!!        VARIABLES AT EACH NODE OF THE MESH.
!!        VARIES SPATIALLY IN 2D (BINARY SELAFIN FORMAT).
!!
!! @warning STSDER used as work array here.
!!
!! @param[in]     XF1 VARIANCE DENSITY DIRECTIONAL SPECTRUM
!! @param[in]     NP1 NPOIN2.NDIRE.NF
      SUBROUTINE DUMP2D
     &(  XF1 , NP1 )
!
      USE DECLARATIONS_TOMAWAC
      USE INTERFACE_TOMAWAC, EX_DUMP2D => DUMP2D
      USE PADINE_MOD
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)          :: NP1
      DOUBLE PRECISION, INTENT(IN) :: XF1(NP1)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER          IP, N_PICS, IPIC
      DOUBLE PRECISION U10   , FMIN  , FMAX
!
      FMIN=FREQ(1)
      FMAX=FREQ(NF)
!
!=====C====================================
!     C COMPUTES THE SELECTED VARIABLES
!=====C====================================
! THE ORDER IN WHICH THE VARIABLES ARE COMPUTED DOES NOT CORRESPOND TO THAT OF
! THE GRAPHICAL OUTPUT IN AN EFFORT TO LIMIT THE NUMBER OF WORKING ARRAYS.
!
!     ------------------------------- RADIATION STRESSES
!
      IF(.NOT.PROINF) THEN
        IF(SORLEO(11).OR.SORLEO(12).OR.SORLEO(13).OR.
     &     SORLEO(14).OR.SORLEO(15) ) CALL RADIAT
     &        ( FX, FY, XK, XF1, CG ,
     &  TSDER,TRA36, TRA37, TRA38, TRA39)
      ENDIF
!
!     ------------------------------- DIRECTIONAL DIR_SPREADING
!
      IF(SORLEO(4)) THEN
        CALL DIR_SPREAD( SPREAD, XF1, NDIRE, NF, NPOIN2)
      ENDIF
!
!     ------------------------------- MEAN DIRECTION
!
      IF(SORLEO(3)) THEN
        CALL TETMOY( DMOY, XF1, NDIRE, NF  , NPOIN2)
        IF(TRIGO) THEN
          DO IP=1,NPOIN2
            DMOY(IP)=(PISUR2-DMOY(IP))*RADDEG
          ENDDO
        ELSE
          DO IP=1,NPOIN2
            DMOY(IP)=DMOY(IP)*RADDEG
          ENDDO
        ENDIF
      ENDIF
!
!     ------------------------------- PEAK DIRECTION
!

      IF(SORLEO(40)) THEN
        CALL TETPIC( DPIC, XF1, NDIRE, NF  , NPOIN2)
        IF(TRIGO) THEN
          DO IP=1,NPOIN2
            DPIC(IP)=(PISUR2-DPIC(IP))*RADDEG
          ENDDO
        ELSE
          DO IP=1,NPOIN2
            DPIC(IP)=DPIC(IP)*RADDEG
          ENDDO
        ENDIF
      ENDIF

!
!     ------------------------------- MEAN FREQUENCY FMOY
!
      IF(SORLEO(18).OR.SORLEO(28)) THEN
        CALL FREMOY( FMOY, XF1, NF, NDIRE, NPOIN2)
        IF(SORLEO(28)) THEN
          DO IP=1,NPOIN2
            PTMOY(IP)=1.D0/MIN(MAX(FMOY(IP),FMIN),FMAX)
          ENDDO
        ENDIF
      ENDIF
!
!     ------------------------------- MEAN FREQUENCY FM01
!
      IF(SORLEO(19).OR.SORLEO(29)) THEN
        CALL FREM01(FRM01, XF1,  NF, NDIRE, NPOIN2)
        IF (SORLEO(29)) THEN
          DO IP=1,NPOIN2
            PTM01(IP)=1.D0/MIN(MAX(FRM01(IP),FMIN),FMAX)
          ENDDO
        ENDIF
      ENDIF
!
!     ------------------------------- MEAN FREQUENCY FM02
!
      IF (SORLEO(20).OR.SORLEO(30)) THEN
        CALL FREM02(FRM02, XF1, NF, NDIRE, NPOIN2)
        IF (SORLEO(30)) THEN
          DO IP=1,NPOIN2
            PTM02(IP)=1.D0/MIN(MAX(FRM02(IP),FMIN),FMAX)
          ENDDO
        ENDIF
      ENDIF
!
!     ------------------------------- DISCRETE PEAK FREQUENCY
!
      IF (SORLEO(21).OR.SORLEO(31)) THEN
        CALL FREPIC( FRPD, XF1,  NF, NDIRE, NPOIN2)
        IF (SORLEO(31)) THEN
          DO IP=1,NPOIN2
            PPTPD(IP)=1.D0/MIN(MAX(FRPD(IP),FMIN),FMAX)
          ENDDO
        ENDIF
      ENDIF
!
!     ------------------------------- PEAK FREQUENCY (READ 5TH ORDER)
!
      IF (SORLEO(22).OR.SORLEO(32)) THEN
        CALL FPREAD( FREA5, XF1, NF, NDIRE, NPOIN2, 5.D0 )
        IF (SORLEO(32)) THEN
          DO IP=1,NPOIN2
            PREA5(IP)=1.D0/MIN(MAX(FREA5(IP),FMIN),FMAX)
          ENDDO
        ENDIF
      ENDIF
!
!     ------------------------------- PEAK FREQUENCY (READ 8TH ORDER)
!
      IF (SORLEO(23).OR.SORLEO(33)) THEN
        CALL FPREAD( FREA8, XF1, NF, NDIRE, NPOIN2, 8.D0  )
        IF (SORLEO(33)) THEN
          DO IP=1,NPOIN2
            PREA8(IP)=1.D0/MIN(MAX(FREA8(IP),FMIN),FMAX)
          ENDDO
        ENDIF
      ENDIF
!
      IF(VENT) THEN
!
!       ------------------------------- DRAG COEFFICIENT
!
        IF(SORLEO(25)) THEN
          DO IP=1,NPOIN2
            U10=UV(IP)**2+VV(IP)**2
            IF (U10.GT.1.D-6) THEN
              CDRA2(IP)=USOLD(IP)**2/U10
            ELSE
              CDRA2(IP)=0.D0
            ENDIF
          ENDDO
        ENDIF
      ENDIF
!
!     ------------------------------- BOTTOM SPEED
!
      IF(.NOT.PROINF) THEN
        IF(SORLEO(16)) THEN
          CALL VITFON(VIFOND,XF1, XK, NF, NPOIN2, NDIRE)
        ENDIF
      ENDIF
!
!     ------------------------------- VARIANCE
!
      IF(SORLEO(1).OR.SORLEO(2)) THEN
        CALL TOTNRJ( VARIAN, XF1, NF, NDIRE, NPOIN2)
!
!     ------------------------------- SIGNIFICANT WAVE HEIGHT
!
        IF(SORLEO(2)) THEN
          DO IP=1,NPOIN2
            IF (VARIAN(IP).GE.0) THEN
              HM0(IP)=4.D0*SQRT(VARIAN(IP))
            ELSE
              HM0(IP)=0
            ENDIF
          ENDDO
        ENDIF
      ENDIF
!
!     ------------------------------- POWER PER UNIT LENGTH
!
      IF(SORLEO(34)) THEN
        CALL WPOWER(XF1, CG, NF, NDIRE, NPOIN2)
      ENDIF
      WSCOEF=1.5
      KAPPA=0.4
      COEF_A = 0.0000003
      COEF_B = 0.00020
      KSI = 0.65 
      IF (SECONDARY) THEN
        DO IPIC=1,5
          DO IP=1,NPOIN2
            HM0_SYS(IPIC, IP) = 0.D0
            TP_SYS(IPIC, IP) = 0.D0
            TMOY_SYS(IPIC, IP) = 0.D0
            DMOY_SYS(IPIC, IP) = 0.D0
          ENDDO
        ENDDO
        CALL SEPIX(XF1, NDIRE, NF, NPOIN2, TETA, FREQ, DFREQ,
     &       N_PICS, UV, VV, VENT,
     &       HM0_SYS, TP_SYS, TMOY_SYS, DMOY_SYS)
      ENDIF
!     
!     ------------------------------- USER FUNCTION
!
      CALL USER_DUMP2D(XF1, NP1)

!
!-----------------------------------------------------------------------
!
      RETURN
      END

