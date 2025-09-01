!> @brief COMPUTES THE CONTRIBUTION OF THE DEPTH-INDUCED
!!        BREAKING SOURCE TERM BASED ON IZUMIYA ET HORIKAWA (1984).
!!
!! @note THIS SOURCE TERM IS LINEAR IN F(FREQ,TETA), AND THE LINEAR
!!       COEFFICIENT DOES NOT VARY WITH TIME.
!!
!! @par Reference
!! IZUMIYA T., HORIKAWA K. (1984) :
!! "WAVE ENERGY EQUATION APPLICABLE IN AND OUTSIDE
!!  THE SURF ZONE". COASTAL ENGINEERING IN JAPAN, VOL 17, PP 119-137.
!!
!! @param[in,out] TSTOT  TOTAL PART OF THE SOURCE TERM CONTRIBUTION
!! @param[in]     F      DIRECTIONAL SPECTRUM
!! @param[in]     FCAR   CHARACTERISTIC FREQUENCY
!! @param[in]     VARIAN SPECTRUM VARIANCE
!! @param[in,out] NF     NUMBER OF FREQUENCIES
!! @param[in,out] NDIRE  NUMBER OF DIRECTIONS
!! @param[in]     NPOIN2 NUMBER OF POINTS IN 2D MESH
!! @param[in]     DT
      SUBROUTINE QBREK4
     &( TSTOT , F     , FCAR  , VARIAN, NF    , NDIRE , NPOIN2,DT)
!
      USE DECLARATIONS_TOMAWAC, ONLY : BETAIH, EM2SIH, GRAVIT, DEPTH,
     &               BETABR, DISSIP_BREAK, DFREQ, DEUPI, CALC_DISSIP,
     &               LIMSINH   
      USE INTERFACE_TOMAWAC, EX_QBREK4 => QBREK4
      IMPLICIT NONE
!
!.....VARIABLES IN ARGUMENT
!     """"""""""""""""""""
      INTEGER, INTENT(IN)   ::          NF    , NDIRE , NPOIN2
      DOUBLE PRECISION, INTENT(IN)   :: F(NPOIN2,NDIRE,NF),DT
      DOUBLE PRECISION, INTENT(IN)   :: VARIAN(NPOIN2),FCAR(NPOIN2)
      DOUBLE PRECISION, INTENT(INOUT):: TSTOT(NPOIN2,NDIRE,NF)
!
!.....LOCAL VARIABLES
!     """""""""""""""""
      INTEGER  JP    , IFF   , IP
      DOUBLE PRECISION COEF  , XKCAR , DEUKD , GG1   , GG2, AUX
!
!
      COEF   = -SQRT(GRAVIT)*BETAIH
!
!.....COMPUTES THE LINEAR COEFFICIENT BETABR : QBREK4 = BETABR * F
!     """""""""""""""""""""""""""""""""""""""""""""""""""""""
      DO IP = 1,NPOIN2
        CALL WNSCOU( XKCAR, FCAR(IP), DEPTH(IP) )
        DEUKD=2.D0*XKCAR*DEPTH(IP)
        IF(DEUKD.GT.LIMSINH) THEN
          GG1=0.D0
        ELSE
          GG1 = DEUKD/SINH(DEUKD)
        ENDIF
        GG2 = 0.5D0*(1.D0+GG1)
        BETABR(IP) = COEF/DEPTH(IP)**1.5*SQRT(VARIAN(IP)*GG1)
     &               *SQRT(MAX(0.D0,GG2*VARIAN(IP)
     &               /(DEPTH(IP)*DEPTH(IP))-EM2SIH))
        DO IFF = 1,NF
          DO JP = 1,NDIRE
            TSTOT(IP,JP,IFF) = TSTOT(IP,JP,IFF)+BETABR(IP)*F(IP,JP,IFF)
          ENDDO                 ! JP
        ENDDO                   ! IFF
!
!....CALCULATE BREAKING DISSPATION (ignoring effect of high frequency tale)
!
        IF (CALC_DISSIP) THEN
          DO IFF = 1,NF
            AUX=DFREQ(IFF)*DEUPI/FLOAT(NDIRE)*DT
            DO JP = 1,NDIRE
              DISSIP_BREAK%R(IP) = DISSIP_BREAK%R(IP) +
     &          AUX*BETABR(IP)*F(IP,JP,IFF)
            ENDDO ! JP
          ENDDO ! IFF
        ENDIF
      ENDDO                     ! IP
!
      RETURN
      END
