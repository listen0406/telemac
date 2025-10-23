!> @brief COMPUTES THE CONTRIBUTION OF THE DEPTH-INDUCED
!!        BREAKING SOURCE TERM BASED ON BATTJES AND JANSSEN (1978).
!!
!! @note THIS SOURCE TERM IS LINEAR IN F(FREQ,TETA), AND THE LINEAR
!!       COEFFICIENT DOES NOT VARY WITH TIME.
!!
!! @par Reference
!! BATTJES AND JANSSEN (1978) :
!! "ENERGY LOSS AND SET-UP DUE TO BREAKING
!!  OF RANDOM WAVES". ICCE'78.
!!
!! @param[in,out] TSTOT  TOTAL PART OF THE SOURCE TERM CONTRIBUTION
!! @param[in]     F      DIRECTIONAL SPECTRUM
!! @param[in]     FCAR   CHARACTERISTIC FREQUENCY
!! @param[in]     VARIAN SPECTRUM VARIANCE
!! @param[in,out] NF     NUMBER OF FREQUENCIES
!! @param[in,out] NDIRE  NUMBER OF DIRECTIONS
!! @param[in]     NPOIN2 NUMBER OF POINTS IN 2D MESH
!! @param[in]     DT
      SUBROUTINE QBREK1
     & ( TSTOT , F     , FCAR  , VARIAN, NF    , NDIRE , NPOIN2,DT)
!
      USE DECLARATIONS_TOMAWAC, ONLY : ALFABJ, GAMBJ1, GAMBJ2, IQBBJ,
     &                 IHMBJ, DEPTH, BETABR, DISSIP_BREAK,DFREQ, DEUPI,
     &                 CALC_DISSIP

      USE INTERFACE_TOMAWAC, EX_QBREK1 => QBREK1
      IMPLICIT NONE
!
!.....VARIABLES IN ARGUMENT
!     """"""""""""""""""""
      INTEGER, INTENT(IN)            :: NF, NDIRE, NPOIN2
      DOUBLE PRECISION, INTENT(IN)   :: F(NPOIN2,NDIRE,NF),DT
      DOUBLE PRECISION, INTENT(IN)   :: VARIAN(NPOIN2),FCAR(NPOIN2)
      DOUBLE PRECISION, INTENT(INOUT):: TSTOT(NPOIN2,NDIRE,NF)
!
!.....LOCAL VARIABLES
!     """""""""""""""""
      INTEGER          JP   , IFF , IP
      DOUBLE PRECISION COEF , HM  , XK8 , XKCAR , B , QB , SEUIL, AUX
!
!.....EXTERNAL FUNCTIONS
!     """"""""""""""""""
!      DOUBLE PRECISION   QBBJ78
!      EXTERNAL           QBBJ78
!
!
      SEUIL=1.D-6
      COEF =-.25D0*ALFABJ
!
!.....COMPUTES THE LINEAR COEFFICIENT BETABR: QBREK1 = BETABR * F
!     """""""""""""""""""""""""""""""""""""""""""""""""""""""
      DO IP = 1,NPOIN2
        IF (VARIAN(IP).GT.SEUIL) THEN
!
!..........COMPUTES THE MAXIMUM WAVE HEIGHT
!          """""""""""""""""""""""""""""""""""""""
          IF(IHMBJ.EQ.1) THEN
            HM  = GAMBJ2*DEPTH(IP)
          ELSEIF(IHMBJ.EQ.2) THEN
            CALL WNSCOU(XKCAR,FCAR(IP),DEPTH(IP))
            XK8 = GAMBJ1/XKCAR
            HM  = XK8*TANH(GAMBJ2*DEPTH(IP)/XK8)
          ENDIF
!
!..........COMPUTES THE FRACTION OF BREAKING WAVES
!          """"""""""""""""""""""""""""""""""""""""""""
          B   = SQRT(8.D0*VARIAN(IP))/HM
          QB  = QBBJ78(B,IQBBJ)
!
          BETABR(IP) = COEF*QB*FCAR(IP)*HM**2/VARIAN(IP)
        ELSE
          BETABR(IP) = 0.D0
        ENDIF
!
!.....TAKES THE SOURCE TERM INTO ACCOUNT
!     """"""""""""""""""""""""""""""""
        DO IFF = 1,NF
          DO JP = 1,NDIRE
            TSTOT(IP,JP,IFF) = TSTOT(IP,JP,IFF)+BETABR(IP)*F(IP,JP,IFF)
          ENDDO ! JP
        ENDDO ! IFF

!
!....CALCULATE BREAKING DISSPATION (ignoring effect of high frequency tale)
!
        IF (CALC_DISSIP) THEN
          DO IFF = 1,NF
            !here the multiplication with DT is to weight this for different substeps
            !the division by DTSI happens in the calling routine
            AUX=DFREQ(IFF)*DEUPI/FLOAT(NDIRE)*DT
            DO JP = 1,NDIRE
              DISSIP_BREAK%R(IP) = DISSIP_BREAK%R(IP) +
     &          AUX*BETABR(IP)*F(IP,JP,IFF)
            ENDDO ! JP
          ENDDO ! IFF
        ENDIF

      ENDDO!IP
!
      RETURN
      END
