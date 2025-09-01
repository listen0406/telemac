!> @brief COMPUTES THE CONTRIBUTION OF THE WAVE BLOCKING SINK TERM USING
!!        THE  PARAMETRISATION OF VAN DER WESTHUYSEN (2012).
!!
!! @par Reference
!! VAN DER WESTHUYSEN (2012):  SPECTRAL
!! MODELLING OF WAVES DISSIPATION ON NEGATIVE
!! CURRENT GRADIENTS
!!
!! @param[in,out] TSTOT  TOTAL PART OF THE SOURCE TERM CONTRIBUTION
!! @param[in,out] F      DIRECTIONAL SPECTRUM
!! @param[in]     CF     ADVECTION FIELD ALONG FREQUENCY
!! @param[in]     XK     DISCRETIZED WAVE NUMBER
!! @param[in]     USOLD  FRICTION VELOCITY AT TIME N
!! @param[in]     USNEW  FRICTION VELOCITY AT TIME N+1
!! @param[in]     NF     NUMBER OF FREQUENCIES
!! @param[in]     NDIRE  NUMBER OF DIRECTIONS
!! @param[in]     NPOIN2 NUMBER OF POINTS IN 2D MESH
!! @param[in,out] F_INT  WORK TABLE
!! @param[in,out] BETOTO WORK TABLE
!! @param[in,out] BETOTN WORK TABLE
      SUBROUTINE QDSCUR
     &( TSTOT , F     , CF    , XK    , USOLD , USNEW ,
     &  NF    , NDIRE , NPOIN2, F_INT , BETOTO, BETOTN)
!
!  REMARKS:
!  ********
!
!  - THE CONSTANT CDSCUR (C"dis,break) UTILISED IN WESTHUYSEN (2012)
!                                    IS EQUAL TO 0.65 BY DEFAULT
!    CDSCUR       COEFFICIENT OF DISSIPATION BY STRONG CURRENT
!  - THE CONSTANT CMOUT4 (Br) UTILISED IN WESTHUYSEN (2007)
!                                    IS EQUAL TO 1.75*10^(-3)
!
      USE DECLARATIONS_TOMAWAC, ONLY : DEUPI,GRAVIT,CMOUT4, CDSCUR,
     &                       CIMPLI, FREQ, DEPTH, PROINF,
     &                       TRA40,TRA41,LIMSINH
! FROM TOMAWAC MODULE
! CIMPLI         IMPLICITATION COEFFICIENT FOR SOURCE TERM INTEG.
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_TOMAWAC, EX_QDSCUR => QDSCUR
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NF,NDIRE,NPOIN2
      DOUBLE PRECISION, INTENT(IN)    :: USNEW(NPOIN2),USOLD(NPOIN2)
      DOUBLE PRECISION, INTENT(IN)    :: XK(NPOIN2,NF)
      DOUBLE PRECISION, INTENT(INOUT) :: F_INT(NPOIN2)
      DOUBLE PRECISION, INTENT(INOUT) :: BETOTO(NPOIN2,NDIRE)
      DOUBLE PRECISION, INTENT(INOUT) :: BETOTN(NPOIN2,NDIRE)
      DOUBLE PRECISION, INTENT(INOUT) :: TSTOT(NPOIN2,NDIRE,NF)
      DOUBLE PRECISION, INTENT(INOUT) :: F(NPOIN2,NDIRE,NF)
      DOUBLE PRECISION, INTENT(IN)    :: CF(NPOIN2,NDIRE,NF)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER JP,IFF,IP
      DOUBLE PRECISION P0O,W,SURDEUPIFREQ,B,DTETAR
      DOUBLE PRECISION CPHAS,CG1,SQBSCMOUT4,DEUKD,SURCMOUT4
      DOUBLE PRECISION CC, USTMP
      
      DOUBLE PRECISION, POINTER :: AA(:), BB(:)
!
!-----------------------------------------------------------------------
!
      AA =>TRA40
      BB =>TRA41
      DTETAR=1.D0/DBLE(NDIRE)
      W=25.D0
      SURCMOUT4=1.D0/CMOUT4
!
!     LOOP ON THE DISCRETISED FREQUENCIES
!
      DO IFF=1,NF
!
        SURDEUPIFREQ=1.D0/(DEUPI*FREQ(IFF))
!
        DO IP=1,NPOIN2
          F_INT(IP)=F(IP,1,IFF)
        ENDDO
        DO JP=2,NDIRE
          DO IP=1,NPOIN2
            F_INT(IP)=F_INT(IP)+F(IP,JP,IFF)
          ENDDO
        ENDDO
        DO IP=1,NPOIN2
          F_INT(IP)=F_INT(IP)*DTETAR
        ENDDO
!
        IF(PROINF) THEN
!
          DO IP=1,NPOIN2
            CPHAS=XK(IP,IFF)*SURDEUPIFREQ
            USTMP = (1.0D0-CIMPLI)*USOLD(IP) +CIMPLI*USNEW(IP)
            P0O=3.D0+TANH(W*(USTMP*CPHAS-0.1D0))
            CG1=0.5D0*GRAVIT*SURDEUPIFREQ
            B=CG1*F_INT(IP)*XK(IP,IFF)**3
            SQBSCMOUT4=SQRT(B*SURCMOUT4)
            AA(IP)=-CDSCUR*SQBSCMOUT4**(P0O/2)
          ENDDO
          DO JP=1,NDIRE
            DO IP=1,NPOIN2
              CC=MAX(CF(IP,JP,IFF)/FREQ(IFF),0.D0)
              BETOTO(IP,JP)=AA(IP)*CC
            ENDDO
          ENDDO
!
        ELSE
!
          DO IP=1,NPOIN2
            CPHAS=XK(IP,IFF)*SURDEUPIFREQ
            USTMP = (1.0D0-CIMPLI)*USOLD(IP) +CIMPLI*USNEW(IP)
            P0O=3.D0+TANH(W*(USTMP*CPHAS-0.1D0))
            DEUKD=2.D0*XK(IP,IFF)*DEPTH(IP)
            IF(DEUKD.GT.LIMSINH) THEN
              CG1=0.5D0/CPHAS
            ELSE
               CG1=(0.5D0+XK(IP,IFF)*DEPTH(IP)/SINH(DEUKD))/CPHAS
            ENDIF
            B=CG1*F_INT(IP)*XK(IP,IFF)**3
            SQBSCMOUT4=SQRT(B*SURCMOUT4)
            AA(IP)=-CDSCUR*SQBSCMOUT4**(P0O/2)
          ENDDO
          !ABR
          DO JP=1,NDIRE
            DO IP=1,NPOIN2
              CC=MAX(CF(IP,JP,IFF)/FREQ(IFF),0.D0)
              BETOTO(IP,JP)=AA(IP)*CC
            ENDDO
          ENDDO
        ENDIF
!
!       TAKES THE SOURCE TERM INTO ACCOUNT
!
        DO JP=1,NDIRE
          DO IP=1,NPOIN2
            TSTOT(IP,JP,IFF)=TSTOT(IP,JP,IFF)
     &      + BETOTO(IP,JP)*F(IP,JP,IFF)
          ENDDO
        ENDDO
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
