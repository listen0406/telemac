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
      INTEGER          IP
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
!      IF (SORLEO(41)) then
         call bidon
!      endif
!
!     ------------------------------- USER FUNCTION
!
      CALL USER_DUMP2D(XF1, NP1)

!
!-----------------------------------------------------------------------
!
      RETURN
      END


      subroutine bidon

      use declarations_tomawac
      IMPLICIT NONE
      integer i

      do i = 1,npoin2
         if (sorleo(41)) then 
            hm0_1(i) = 1
            hm0_2(i) = 2
            hm0_3(i) = 3
            hm0_4(i) = 4
            hm0_5(i) = 5
         endif
         if (sorleo(46)) then 
            tp_1(i) = 1
            tp_2(i) = 2
            tp_3(i) = 3
            tp_4(i) = 4
            tp_5(i) = 5
         endif
         if (sorleo(51)) then 
            tmoy_1(i) = 1.3
            tmoy_2(i) = 2.3
            tmoy_3(i) = 3.3
            tmoy_4(i) = 4.3
            tmoy_5(i) = 5.3
         endif
         if (sorleo(56)) then 
            dmoy_1(i) = 10.
            dmoy_2(i) = 20.
            dmoy_3(i) = 30.
            dmoy_4(i) = 40.
            dmoy_5(i) = 50.
         endif
      enddo

      return
      end
