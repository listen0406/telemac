!> @brief COMPUTES THE PEAK FREQUENCY OF THE VARIANCE SPECTRUM
!!        USING THE SO-CALLED READ METHOD.
!!
!! @param[in,out] FREAD  PEAK FREQUENCY (READ METHOD)
!! @param[in]     F      VARIANCE DENSITY DIRECTIONAL SPECTRUM
!! @param[in]     NF     NUMBER OF FREQUENCIES
!! @param[in]     NDIRE  NUMBER OF DIRECTIONS
!! @param[in]     NPOIN2 NUMBER OF POINTS IN 2D MESH
!! @param[in]     EXPO   EXPONENT OF READ METHOD
      SUBROUTINE FPREAD
     &( FREAD, F, NF, NDIRE, NPOIN2, EXPO)
!
      USE DECLARATIONS_TOMAWAC, ONLY : DEUPI, FREQ, DFREQ, TAILF
!
      USE INTERFACE_TOMAWAC, EX_FPREAD => FPREAD
      IMPLICIT NONE
!
!.....VARIABLES IN ARGUMENT
!     """"""""""""""""""""
      INTEGER,          INTENT(IN) :: NF    , NDIRE , NPOIN2
      DOUBLE PRECISION, INTENT(IN) :: EXPO  , F(NPOIN2,NDIRE,NF)
      DOUBLE PRECISION, INTENT(INOUT) :: FREAD(NPOIN2)
!
!.....LOCAL VARIABLES
!     """""""""""""""""
      INTEGER  JP    , JF    , IP
      DOUBLE PRECISION SEUIL , AUXI  , COEFN  , COEFD , DTETAR, DENOM,E
!
!
      SEUIL =1.D-20
      DTETAR=DEUPI/DBLE(NDIRE)
      DO IP = 1,NPOIN2
        FREAD(IP)=0.D0
        DENOM=0.D0
!
!       ------------------------------------------------------C
!       SUMS UP THE CONTRIBUTIONS FOR THE DISCRETISED PART OF THE SPECTRUM     C
!       ------------------------------------------------------C
        DO JF=1,NF
!
!.......INTEGRATES WRT DIRECTIONS TO GET E(F)
!       """""""""""""""""""""""""""""""""""""""""""""""""
          E = 0.D0
          DO JP=1,NDIRE
            E = E + F(IP,JP,JF)*DTETAR
          ENDDO               ! JP
!
!.......SUMS UP THE CONTRIBUTION OF THE FREQUENCY F
!       """""""""""""""""""""""""""""""""""""""""""
          IF (E.GT.SEUIL) THEN
            AUXI = E**EXPO*DFREQ(JF)
            FREAD(IP) = FREAD(IP)+AUXI*FREQ(JF)
            DENOM = DENOM+AUXI
          ENDIF
!
        ENDDO                  ! JF
!
!-----C-------------------------------------------------------------C
!-----C (OPTIONALLY) TAKES INTO ACCOUNT THE HIGH-FREQUENCY PART     C
!-----C-------------------------------------------------------------C
        IF (TAILF.GT.1.D0) THEN
          COEFN=FREQ(NF)**2/(TAILF*EXPO-2.D0)
          COEFD=FREQ(NF)   /(TAILF*EXPO-1.D0)
          AUXI=E**EXPO
          FREAD(IP) = FREAD(IP)+AUXI*COEFN
          DENOM = DENOM+AUXI*COEFD
        ENDIF
!
!-----C-------------------------------------------------------------C
!-----C COMPUTES THE PEAK FREQUENCY                                 C
!-----C-------------------------------------------------------------C
        IF (DENOM.LT.1.D-90) THEN
          FREAD(IP) = SEUIL
        ELSE
          FREAD(IP) = FREAD(IP)/DENOM
        ENDIF
      ENDDO                     ! IP
!
      RETURN
      END
