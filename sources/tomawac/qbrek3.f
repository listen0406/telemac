!> @brief COMPUTES THE CONTRIBUTION OF THE DEPTH-INDUCED
!!        BREAKING SOURCE TERM BASED ON ROELVINK (1993).
!!
!! @note THIS SOURCE TERM IS LINEAR IN F(FREQ,TETA), AND THE LINEAR
!!       COEFFICIENT DOES NOT VARY WITH TIME.
!!
!! @par Reference
!! ROELVINK (1993) :
!! "DISSIPATION IN RANDOM WAVE GROUPS INCIDENT ON A
!!  BEACH". COASTAL ENG. VOL 19, PP 127-150.
!!
!! @param[in,out] TSTOT  TOTAL PART OF THE SOURCE TERM CONTRIBUTION
!! @param[in]     F      DIRECTIONAL SPECTRUM
!! @param[in]     FCAR   CHARACTERISTIC FREQUENCY
!! @param[in]     VARIAN SPECTRUM VARIANCE
!! @param[in,out] NF     NUMBER OF FREQUENCIES
!! @param[in,out] NDIRE  NUMBER OF DIRECTIONS
!! @param[in]     NPOIN2 NUMBER OF POINTS IN 2D MESH
!! @param[in]     DT
      SUBROUTINE QBREK3
     &( TSTOT , F     , FCAR  , VARIAN, NF    , NDIRE, NPOIN2,DT)
!
      USE DECLARATIONS_TOMAWAC, ONLY : PISUR2, DEUPI, ALFARO, GAMARO,
     &  GAM2RO, IEXPRO, IDISRO, DEPTH, BETABR, DISSIP_BREAK, DFREQ, 
     &  DEUPI, CALC_DISSIP
      USE INTERFACE_TOMAWAC, EX_QBREK3 => QBREK3
      IMPLICIT NONE
!
!.....VARIABLES IN ARGUMENT
!     """"""""""""""""""""
      INTEGER, INTENT(IN)   ::  NF    , NDIRE , NPOIN2
      DOUBLE PRECISION, INTENT(IN)   :: F(NPOIN2,NDIRE,NF),DT
      DOUBLE PRECISION, INTENT(IN)   :: VARIAN(NPOIN2), FCAR(NPOIN2)
      DOUBLE PRECISION, INTENT(INOUT):: TSTOT(NPOIN2,NDIRE,NF)
!
!.....LOCAL VARIABLES
!     """""""""""""""""
      INTEGER  JP    , IFF   , IP
      DOUBLE PRECISION COEF1 , COEF2 , SEUIL, AUX
      DOUBLE PRECISION A     , XM    , SIGMA , BX    , FN
!
!.....EXTERNAL FUNCTIONS
!     """"""""""""""""""
!      DOUBLE PRECISION   GAMMLN, QGAUSS
!      EXTERNAL           GAMMLN, QGAUSS
!
!
      SEUIL  = 1.D-6
      COEF1  = -2.D0*ALFARO
      COEF2  = 8.D0/(GAMARO**2)
!
      IF(IDISRO.EQ.1) THEN
!
!.......COMPUTES THE LINEAR COEFFICIENT BETABR (WEIBULL FIT)
!       """""""""""""""""""""""""""""""""""""""""""""""""""""
        DO IP = 1,NPOIN2
          IF (VARIAN(IP).GT.SEUIL) THEN
            BX    = COEF2*VARIAN(IP)/(DEPTH(IP)*DEPTH(IP))
            SIGMA = SQRT(8.D0*VARIAN(IP))/DEPTH(IP)
            XM    = 1.D0 + 0.7D0*(TAN(PISUR2*SIGMA/GAM2RO))**2
            A     = EXP(XM*(GAMMLN(1.D0+1.D0/XM,DEUPI)))
            IF(XM.GT.98.D0) THEN
              FN = 1.D0
            ELSE
              FN = QGAUSS(BX,IEXPRO,A,XM)
            ENDIF
            BETABR(IP) = COEF1*FCAR(IP)*FN
          ELSE
            BETABR(IP) = 0.D0
          ENDIF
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
!
      ELSE
!
!.......COMPUTES THE LINEAR COEFFICIENT BETA (RAYLEIGH FIT)
!       """"""""""""""""""""""""""""""""""""""""""""""""""""""
        DO IP = 1,NPOIN2
          BX = COEF2*VARIAN(IP)/(DEPTH(IP)**2)
          XM = 1.D0
          A  = 1.D0
          FN = QGAUSS(BX,IEXPRO,A,XM)
          BETABR(IP) = COEF1*FCAR(IP)*FN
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
