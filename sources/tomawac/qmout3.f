!                       *****************
                        SUBROUTINE QMOUT3
!                       *****************
!
     &( TSTOT, TSDER, F, XK, NF, NDIRE, NPOIN2, B0SURBR,
     &  F_INT, TAUX3, DBLESOM, BSURBR )
!
!**********************************************************************
! TOMAWAC   V6P3                                  23/06/2011
!**********************************************************************
!
!brief   COMPUTES THE CONTRIBUTION OF THE WHITECAPPING SINK TERM USING
!+          THE  PARAMETRISATION of ARDHUIN ET AL.(2010).
!
!reference
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| BETA           |<->| WORK TABLE
!| BETOTN         |<->| WORK TABLE
!| BETOTO         |<->| WORK TABLE
!| ENRJ           |-->| SPECTRUM VARIANCE
!| F              |-->| DIRECTIONAL SPECTRUM
!| FMOY           |-->| MEAN SPECTRAL FRQUENCY FMOY
!| XK             |-->| DISCRETIZED WAVE NUMBER
!| XKMOY          |-->| AVERAGE WAVE NUMBER
!| NF             |-->| NUMBER OF FREQUENCIES
!| NDIRE          |-->| NUMBER OF DIRECTIONS
!| NPOIN2         |-->| NUMBER OF POINTS IN 2D MESH
!| TAUX1          |<->| WORK TABLE
!| TSDER          |<->| DERIVED PART OF THE SOURCE TERM CONTRIBUTION
!| TSTOT          |-->| TOTAL PART OF THE SOURCE TERM CONTRIBUTION
!| USNEW          |-->| FRICTION VELOCITY AT TIME N+1
!| USOLD          |<->| FRICTION VELOCITY AT TIME N
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~!
!  APPELS :    - PROGRAMME(S) APPELANT  : SEMIMP
!  ********    - PROGRAMME(S) APPELE(S) :    -
!
!  REMARKS:
!  ********
!
!  - THE CONSTANT CMOUT7 (Cdis) UTILISED IN ARDHUIN ET AL.(2010)
!                                    IS EQUAL TO 2.2*10^(-5)
!  - THE CONSTANT CMOUT8 (Br) UTILISED IN ARDHUIN ET AL.(2010)
!                                    IS EQUAL TO 0.9*10^(-3)
!  - THE CONSTANT CMOUT9 (\delta) UTILISED IN ARDHUIN ET AL.
!                                    (2010) IS EQUAL TO 0.3
!  - THE CONSTANT CMOUT10 (\Delta) UTILISED IN ARDHUIN ET AL.(2010)
!                                    IS EQUAL TO 80.
!  - THE CONSTANT CMOUT11 (p) UTILISED IN ARDHUIN ET AL.(2010)
!                                    IS EQUAL TO 2.
!
      USE DECLARATIONS_TOMAWAC, ONLY : DEUPI, GRAVIT, CIMPLI,
     &                       PROINF, DEPTH, FREQ, TETA, RAISF, CMOUT7,
     &  CMOUT8, CMOUT9, CMOUT10, CMOUT11, CMOUT12, CMOUT13
!     , BSURBR
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_TOMAWAC, EX_QMOUT3 => QMOUT3
      IMPLICIT NONE
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NF,NDIRE,NPOIN2
      DOUBLE PRECISION, INTENT(IN)    :: XK(NPOIN2,NF)
      DOUBLE PRECISION, INTENT(INOUT) :: BSURBR(NPOIN2,NDIRE,NF)
      DOUBLE PRECISION, INTENT(INOUT) :: B0SURBR(NPOIN2),F_INT(NPOIN2)
      DOUBLE PRECISION, INTENT(INOUT) :: TAUX3(NPOIN2),DBLESOM(NPOIN2)
      DOUBLE PRECISION, INTENT(INOUT) :: TSTOT(NPOIN2,NDIRE,NF)
      DOUBLE PRECISION, INTENT(INOUT) :: TSDER(NPOIN2,NDIRE,NF)
      DOUBLE PRECISION, INTENT(INOUT) :: F(NPOIN2,NDIRE,NF)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER JP, JP2, IFF, IFF2, IP
      INTEGER LIMIFF
!      INTEGER CMOUT11, LIMIFF
!      DOUBLE PRECISION CMOUT7, CMOUT8, CMOUT9, CMOUT10, CMOUT12
      DOUBLE PRECISION DTETAR, M1, M2, M3, M4, C1, C2!, CMOUT13
      DOUBLE PRECISION DEUPIFREQ, CPHAS, BR, CG1, KD, YB
      DOUBLE PRECISION DTETASAT, BETA
      DOUBLE PRECISION DK, CPHASP
      DOUBLE PRECISION DEUPIFREQ2
!
!-----------------------------------------------------------------------
!     DTETAR = DEUPI/DBLE(NDIRE)
!     F_INT IS NOT DIVIDED BY DEUPI THEN
      DTETAR = 1.D0/DBLE(NDIRE)
!
c$$$      CMOUT7  = 0.000022D0 ! *C_sat*
c$$$      CMOUT8  = 0.0009D0 ! *Br*
c$$$      CMOUT9  = 0.3D0 ! *delta_d* ponderation terme saturation
c$$$      CMOUT10 = 80.D0/360.D0*DEUPI ! *Delta_theta*
c$$$      CMOUT11 = 2 ! *s_B*
c$$$      CMOUT12 = 0.5D0
c$$$      CMOUT13 = 0.40344D0 ! *C_cu* (0.40344D0 --> T471f)
!
!     CONSTANTE DU TERME S_BK,CU
      C2=-56.8D0/DEUPI/DEUPI*CMOUT13
!
!     COEFFS DE PROF. FINIE
      M1=0.2428
      M2=1.9995
      M3=-2.5709
      M4=1.3286
!
      DO IFF=1,NF
!
!       INITIALISATION DES TERMES SOUVENT UTILISES 
!       ET VARIANT EN SHALLOW WATER
!
        DEUPIFREQ=DEUPI*FREQ(IFF)
        C1=-CMOUT7*DEUPIFREQ
        DO IP=1,NPOIN2
          DBLESOM(IP)=0.D0
          B0SURBR(IP)=0.D0
          IF (PROINF) THEN
            CG1=0.5D0*GRAVIT/DEUPIFREQ
            TAUX3(IP) = CG1*XK(IP,IFF)**3/CMOUT8
          ELSE
            KD = MIN(XK(IP,IFF)*DEPTH(IP),350.D0)
            YB = TANH(KD)
            BR = CMOUT8*YB*(M4*YB**3 + M3*YB*YB + M2*YB + M1)
            CPHAS = XK(IP,IFF)/DEUPIFREQ
            CG1=(0.5D0+XK(IP,IFF)*DEPTH(IP)/SINH(KD+KD))/CPHAS
            TAUX3(IP)= CG1*XK(IP,IFF)**3/BR
          ENDIF
        ENDDO
!     ----------------------------------------------------
!     CALCUL DE Q_SAT
!     Particularites :
!     - Calcul de B0 obligatoirement à l'issu de 
!       la premiere boucle sur les directions (car max sur TOUTES
!       les directions)
!     - BRP (Br_prime) (shallow-water) depend de k et D, il est calcule dans
!       la boucle de espace+freq+direction
!     ----------------------------------------------------
        DO JP = 1,NDIRE
          DO IP=1,NPOIN2
            F_INT(IP)=0.D0
          ENDDO
!
          DO JP2 = 1,NDIRE
            DTETASAT=ABS(TETA(JP)-TETA(JP2))
            IF (DTETASAT.LE.CMOUT10) THEN
              DO IP=1,NPOIN2
                F_INT(IP)=F_INT(IP)
     &          + F(IP,JP2,IFF)*COS(DTETASAT)**CMOUT11
              ENDDO
            ENDIF
          ENDDO
!
          DO IP=1,NPOIN2
            F_INT(IP)=F_INT(IP)*DTETAR
            BSURBR(IP,JP,IFF)   = F_INT(IP)*TAUX3(IP)
            B0SURBR(IP)=MAX(BSURBR(IP,JP,IFF),B0SURBR(IP))
          ENDDO
        ENDDO
!
!         CALCUL DU BREAKING CULUMATIVE SOURCE TERM
!         -F_INT stocke la somme sur theta du calcul de B
!         -DBLESOM stocke la double somme pour le calcul de S_bk,cu  
!         -LIMIFF is the integer difference in frequency bands
!          between the "large breakers" and short "wiped-out waves" 
!
!        IF (CMOUT13.GT.0.01) THEN
        LIMIFF=NINT(-LOG(CMOUT12)/LOG(RAISF))
        IF (IFF.GT.LIMIFF) THEN
!
          DO IFF2=1,IFF-LIMIFF
            DEUPIFREQ2=DEUPI*FREQ(IFF2)
            DO IP=1,NPOIN2
              TAUX3(IP)=0.D0
            ENDDO
            DO JP=1,NDIRE
              DO IP=1,NPOIN2
                TAUX3(IP) = TAUX3(IP)
     &          +MAX(SQRT(BSURBR(IP,JP,IFF2))-1.D0,0.D0)**2
              ENDDO
            ENDDO
            IF (PROINF) THEN
              DO IP=1,NPOIN2
                CG1 = 0.5D0*GRAVIT/DEUPIFREQ2
                CPHAS=XK(IP,IFF)/DEUPIFREQ
                CPHASP=XK(IP,IFF2)/DEUPIFREQ2
                DK=DEUPI*(FREQ(IFF2+1)-FREQ(IFF2))/CG1
                DBLESOM(IP)=DBLESOM(IP)
     &          + TAUX3(IP)*DTETAR*(CPHASP-CPHAS)*DK*CMOUT8
              ENDDO
            ELSE
              DO IP=1,NPOIN2
                CPHAS=XK(IP,IFF)/DEUPIFREQ
                CPHASP=XK(IP,IFF2)/DEUPIFREQ2
                KD = MIN(XK(IP,IFF2)*DEPTH(IP),350.D0)
                YB = TANH(KD)
                BR = CMOUT8*YB*(M4*YB**3 + M3*YB*YB + M2*YB + M1)
                CG1=( 0.5D0+XK(IP,IFF2)*DEPTH(IP)/SINH(KD+KD) )/CPHAS
                DK=DEUPI*(FREQ(IFF2+1)-FREQ(IFF2))/CG1
                DBLESOM(IP)=DBLESOM(IP)
     &          + TAUX3(IP)*DTETAR*(CPHASP-CPHAS)*DK*BR
              ENDDO
            ENDIF
          ENDDO
        ENDIF
!       BETA : sum of the saturation and breaking cumulative term 
        DO JP=1,NDIRE
          DO IP=1,NPOIN2
            BETA = C1*((1.D0-CMOUT9)*MAX(BSURBR(IP,JP,IFF)-1.D0,0.D0)**2
     &      +CMOUT9*MAX(B0SURBR(IP)-1.D0,0.D0)**2)
     &      +C2*DBLESOM(IP)
            TSTOT(IP,JP,IFF) = TSTOT(IP,JP,IFF) + BETA*F(IP,JP,IFF)
            TSDER(IP,JP,IFF) = TSDER(IP,JP,IFF) + BETA
          ENDDO
        ENDDO
!       ENDIF (pour la condition (CMOUT13.GT.0.01))
      ENDDO
!      
      RETURN
      END
