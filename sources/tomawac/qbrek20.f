!                   ******************
                    SUBROUTINE QBREK20
!                   ******************
!
     & (F     , FCAR  , VARIAN, NF    , NDIRE , NPOIN2,DT)
!
!***********************************************************************
! TOMAWAC   V6P1                                   23/06/2011
!***********************************************************************
!
!brief    COMPUTES THE CONTRIBUTION OF THE DEPTH-INDUCED
!+                BREAKING SOURCE TERM BASED ON THORNTON AND GUZA (1983).
!
!note     THIS SOURCE TERM IS LINEAR IN F(FREQ,TETA), AND THE LINEAR
!+          COEFFICIENT DOES NOT VARY WITH TIME.
!
!reference  THORNTON AND GUZA (1983) :
!+                     "TRANSFORMATION OF WAVE HEIGHT DISTRIBUTION".
!
!history  F. BECQ; M. BENOIT (EDF/DER/LNH)
!+        14/02/96
!+        V1P1
!+
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| BORETG         |-->| COEFFICIENT B OF WAVE BREAKING TG MODEL
!| DEPTH          |-->| WATER DEPTH
!| F              |<->| DIRECTIONAL SPECTRUM
!| FCAR           |-->| CHARACTERISTIC FREQUENCY
!| GAMATG         |-->| GAMMA CONSTANT OF WAVE BREAKING TG MODEL
!| IWHTG          |-->| WEIGHT. FUN.SELECTION OF WAVE BREAKING TG MODEL
!| NF             |-->| NUMBER OF FREQUENCIES
!| NDIRE          |-->| NUMBER OF DIRECTIONS
!| NPOIN2         |-->| NUMBER OF POINTS IN 2D MESH
!| VARIAN         |-->| SPECTRUM VARIANCE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_TOMAWAC, ONLY : DEUPI, BORETG, GAMATG, IWHTG,
     & DEPTH, BETABR, DISSIP_BREAK, DEUPI, CALC_DISSIP,
     & NDTBRK, XDTBRK
!
      USE INTERFACE_TOMAWAC, EX_QBREK20 => QBREK20
      IMPLICIT NONE
!
!.....VARIABLES IN ARGUMENT
!     """"""""""""""""""""
      INTEGER, INTENT(IN)            :: NF, NDIRE, NPOIN2
      DOUBLE PRECISION, INTENT(INOUT):: F(NPOIN2,NDIRE,NF)
      DOUBLE PRECISION, INTENT(IN)   :: VARIAN(NPOIN2),FCAR(NPOIN2),DT
!
!.....LOCAL VARIABLES
!     """""""""""""""""
      INTEGER  JP,IFF,IP,IDT
      DOUBLE PRECISION COEF  , GAMMA2
      DOUBLE PRECISION SOMME,VARLOC,DTN,BETA_TMP
      DOUBLE PRECISION,PARAMETER :: SEUIL=1.D-6
!
      SOMME=(XDTBRK**NDTBRK-1.D0)/(XDTBRK-1.D0)

      GAMMA2 = GAMATG**2
      COEF   = -24.D0*SQRT(DEUPI)*BORETG**3/GAMMA2
      DO IP = 1,NPOIN2
        IF (VARIAN(IP).GT.SEUIL) THEN
          VARLOC = VARIAN(IP)
          DTN=DT/SOMME
          DO IDT=1,NDTBRK
  !.........COMPUTES THE LINEAR COEFFICIENT BETABR : QBREK2 = BETABR * F
  !         WITH THE WEIGHT FUNCTION W(H) = CONSTANT
            IF (IWHTG.EQ.1) THEN
              BETA_TMP = COEF*8.D0*SQRT(VARLOC**5)*FCAR(IP)
     &         /(GAMMA2*DEPTH(IP)**5)
              ELSEIF (IWHTG.EQ.2) THEN
                BETA_TMP = (COEF*SQRT(VARLOC**3)*FCAR(IP)/
     &          DEPTH(IP)**3)*(1.D0-1.D0/(1.D0+VARLOC*8.D0
     &          /(GAMMA2*DEPTH(IP)*DEPTH(IP)))**2.5D0)
            ENDIF
            !beta_tmp is negative
            VARLOC = MAX(VARLOC*(1.D0+DTN*BETA_TMP),0.0D0)
            DTN=DTN*XDTBRK
          ENDDO
          BETA_TMP = VARLOC/VARIAN(IP)
          
  !
  !.....TAKES THE SOURCE TERM INTO ACCOUNT
  !     """"""""""""""""""""""""""""""""

          DO IFF = 1,NF
            DO JP = 1,NDIRE
              F(IP,JP,IFF) = F(IP,JP,IFF)*BETA_TMP
            ENDDO ! JP
          ENDDO ! IFF
          IF (CALC_DISSIP) THEN
            DISSIP_BREAK%R(IP) = (VARLOC-VARIAN(IP))/DT
          ENDIF
          !update definition for output to be the same as previous runs
          BETABR(IP) = -(1.D0-BETA_TMP)/DT
        ELSE
          BETABR(IP) = 0.D0
          IF (CALC_DISSIP) THEN
            DISSIP_BREAK%R(IP) = 0.D0
          ENDIF
        ENDIF
      ENDDO ! IP
    
!
      RETURN
      END SUBROUTINE
