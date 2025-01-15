!                   ******************
                    SUBROUTINE QBREK40
!                   ******************
!
     &(F     , FCAR  , VARIAN, NF    , NDIRE , NPOIN2,DT)
!
!***********************************************************************
! TOMAWAC   V6P1                                   23/06/2011
!***********************************************************************
!
!brief    COMPUTES THE CONTRIBUTION OF THE DEPTH-INDUCED
!+                BREAKING SOURCE TERM BASED ON IZUMIYA ET HORIKAWA (1984).
!
!note     THIS SOURCE TERM IS LINEAR IN F(FREQ,TETA), AND THE LINEAR
!+          COEFFICIENT DOES NOT VARY WITH TIME.
!
!reference  IZUMIYA T., HORIKAWA K. (1984) :
!+                     "WAVE ENERGY EQUATION APPLICABLE IN AND OUTSIDE
!+                      THE SURF ZONE". COASTAL ENGINEERING IN JAPAN, VOL 17, PP 119-137.
!
!history  F. BECQ; M. BENOIT (EDF/DER/LNH)
!+        26/03/96
!+        V1P1
!+
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| DEPTH          |-->| WATER DEPTH
!| F              |-->| DIRECTIONAL SPECTRUM
!| FCAR           |-->| CHARACTERISTIC FREQUENCY
!| NF             |-->| NUMBER OF FREQUENCIES
!| NDIRE          |-->| NUMBER OF DIRECTIONS
!| NPOIN2         |-->| NUMBER OF POINTS IN 2D MESH
!| TSTOT          |<->| TOTAL PART OF THE SOURCE TERM CONTRIBUTION
!| VARIAN         |-->| SPECTRUM VARIANCE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_TOMAWAC, ONLY : BETAIH, EM2SIH, GRAVIT, DEPTH,
     &                BETABR, DISSIP_BREAK, DEUPI, CALC_DISSIP,
     & NDTBRK, XDTBRK     
      USE INTERFACE_TOMAWAC, EX_QBREK40 => QBREK40
      IMPLICIT NONE
!
!.....VARIABLES IN ARGUMENT
!     """"""""""""""""""""
      INTEGER, INTENT(IN)            :: NF,NDIRE,NPOIN2
      DOUBLE PRECISION, INTENT(INOUT):: F(NPOIN2,NDIRE,NF)
      DOUBLE PRECISION, INTENT(IN)   :: VARIAN(NPOIN2),FCAR(NPOIN2),DT
!
!.....LOCAL VARIABLES
!     """""""""""""""""
      INTEGER  JP,IFF,IP,IDT
      DOUBLE PRECISION COEF  , XKCAR , DEUKD , GG1   , GG2
      DOUBLE PRECISION SOMME,VARLOC,DTN,BETA_TMP
      DOUBLE PRECISION,PARAMETER :: SEUIL=1.D-6      
!
      SOMME=(XDTBRK**NDTBRK-1.D0)/(XDTBRK-1.D0)
!
      COEF   = -SQRT(GRAVIT)*BETAIH
!
!.....COMPUTES THE LINEAR COEFFICIENT BETABR : QBREK4 = BETABR * F
!     """""""""""""""""""""""""""""""""""""""""""""""""""""""
      DO IP = 1,NPOIN2
        IF (VARIAN(IP).GT.SEUIL) THEN
          VARLOC = VARIAN(IP)
          DTN=DT/SOMME
          DO IDT=1,NDTBRK
            CALL WNSCOU( XKCAR, FCAR(IP), DEPTH(IP) )
            DEUKD=2.D0*XKCAR*DEPTH(IP)
            IF (DEUKD.GT.7.D2) THEN
              GG1 = 0.D0
              GG2 = 0.5D0
            ELSE
              GG1 = DEUKD/SINH(DEUKD)
              GG2 = 0.5D0*(1.D0+GG1)
            ENDIF
            BETA_TMP = COEF/DEPTH(IP)**1.5*SQRT(VARLOC*GG1)
     &               *SQRT(MAX(0.D0,GG2*VARLOC
     &               /(DEPTH(IP)*DEPTH(IP))-EM2SIH))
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
