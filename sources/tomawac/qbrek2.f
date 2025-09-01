!> @brief COMPUTES THE CONTRIBUTION OF THE DEPTH-INDUCED
!!        BREAKING SOURCE TERM BASED ON THORNTON AND GUZA (1983).
!!
!! @note THIS SOURCE TERM IS LINEAR IN F(FREQ,TETA), AND THE LINEAR
!!       COEFFICIENT DOES NOT VARY WITH TIME.
!!
!! @par Reference
!! THORNTON AND GUZA (1983) :
!! "TRANSFORMATION OF WAVE HEIGHT DISTRIBUTION".
!!
!! @param[in,out] TSTOT  TOTAL PART OF THE SOURCE TERM CONTRIBUTION
!! @param[in]     F      DIRECTIONAL SPECTRUM
!! @param[in]     FCAR   CHARACTERISTIC FREQUENCY
!! @param[in]     VARIAN SPECTRUM VARIANCE
!! @param[in,out] NF     NUMBER OF FREQUENCIES
!! @param[in,out] NDIRE  NUMBER OF DIRECTIONS
!! @param[in]     NPOIN2 NUMBER OF POINTS IN 2D MESH
!! @param[in]     DT
      SUBROUTINE QBREK2
     & ( TSTOT , F     , FCAR  , VARIAN, NF    , NDIRE , NPOIN2,DT)
!
      USE DECLARATIONS_TOMAWAC, ONLY : DEUPI, BORETG, GAMATG, IWHTG,
     & DEPTH, BETABR, DISSIP_BREAK, DFREQ, DEUPI, CALC_DISSIP
!
      USE INTERFACE_TOMAWAC, EX_QBREK2 => QBREK2
      IMPLICIT NONE
!
!.....VARIABLES IN ARGUMENT
!     """"""""""""""""""""
      INTEGER, INTENT(IN)            :: NF, NDIRE, NPOIN2
      DOUBLE PRECISION, INTENT(IN)   :: F(NPOIN2,NDIRE,NF),DT
      DOUBLE PRECISION, INTENT(IN)   :: VARIAN(NPOIN2), FCAR(NPOIN2)
      DOUBLE PRECISION, INTENT(INOUT):: TSTOT(NPOIN2,NDIRE,NF)
!
!.....LOCAL VARIABLES
!     """""""""""""""""
      INTEGER  JP    , IFF   , IP
      DOUBLE PRECISION COEF  , GAMMA2, AUX
!
      GAMMA2 = GAMATG**2
      COEF   = -24.D0*SQRT(DEUPI)*BORETG**3/GAMMA2
!
      IF (IWHTG.EQ.1) THEN
!
!.......COMPUTES THE LINEAR COEFFICIENT BETABR : QBREK2 = BETABR * F
!       WITH THE WEIGHT FUNCTION W(H) = CONSTANT
!       """""""""""""""""""""""""""""""""""""""""""""""""""""""
        DO IP = 1,NPOIN2
          BETABR(IP) = COEF*8.D0*SQRT(VARIAN(IP)**5)*FCAR(IP)
     &             /(GAMMA2*DEPTH(IP)**5)
          DO IFF = 1,NF
            DO JP = 1,NDIRE
              TSTOT(IP,JP,IFF) = TSTOT(IP,JP,IFF)
     &             +BETABR(IP)*F(IP,JP,IFF)
            ENDDO               ! JP
          ENDDO                 ! IFF
!
!....CALCULATE BREAKING DISSPATION (ignoring effect of high frequency tale)
!
          IF (CALC_DISSIP) THEN
            DO IFF = 1,NF
              AUX=DFREQ(IFF)*DEUPI/FLOAT(NDIRE)*DT
              DO JP = 1,NDIRE
                DISSIP_BREAK%R(IP) = DISSIP_BREAK%R(IP) +
     &            AUX*BETABR(IP)*F(IP,JP,IFF)
              ENDDO ! JP
            ENDDO ! IFF
          ENDIF
        ENDDO

!
      ELSEIF (IWHTG.EQ.2) THEN
!
!.......COMPUTES THE LINEAR COEFFICIENT BETA : QBREK2 = BETABR * F
!       WITH THE WEIGHT FUNCTION W(H) != CONSTANT
!       """""""""""""""""""""""""""""""""""""""""""""""""""""""
        DO IP = 1,NPOIN2
          BETABR(IP) = (COEF*SQRT(VARIAN(IP)**3)*FCAR(IP)/
     &              DEPTH(IP)**3)*(1.D0-1.D0/(1.D0+VARIAN(IP)*8.D0
     &              /(GAMMA2*DEPTH(IP)*DEPTH(IP)))**2.5D0)
          DO IFF = 1,NF
            DO JP = 1,NDIRE
              TSTOT(IP,JP,IFF) = TSTOT(IP,JP,IFF)
     &             +BETABR(IP)*F(IP,JP,IFF)
            ENDDO               ! JP
          ENDDO                 ! IFF
!
!....CALCULATE BREAKING DISSPATION (ignoring effect of high frequency tale)
!
          IF (CALC_DISSIP) THEN
            DO IFF = 1,NF
              AUX=DFREQ(IFF)*DEUPI/FLOAT(NDIRE)*DT
              DO JP = 1,NDIRE
                DISSIP_BREAK%R(IP) = DISSIP_BREAK%R(IP) +
     &            AUX*BETABR(IP)*F(IP,JP,IFF)
              ENDDO ! JP
            ENDDO ! IFF
          ENDIF
        ENDDO ! IP
      ENDIF
!
      RETURN
      END
