!                   *******************
                    SUBROUTINE QDISWELL
!                   *******************
!
     &( TSTOT , TSDER , F     , XK    ,  NF    , NDIRE , NPOIN2,
     &  COSWD , USTAR , Z0M   , F_INT , UORB   , CTTAB , CVTAB ,
     &  FWUORB)
!
!***********************************************************************
! TOMAWAC   V8P4                                 28/09/2023
!***********************************************************************
!
!brief    COMPUTES THE SWELL DISSIPATION (SINK TERM) BASED ON
!+            ARDHUIN ET AL. (2010) FIRST IMPLEMENTED IN WAVEWATCH III
!+            (see "ST4" method with T471f parameterization)
!
!reference  ARDHUIN ET AL. (2008a) :
!+                     "SPECTRAL WAVE DISSIPATION BASED ON
!+                      OBSERVATIONS : A GLOBAL VALIDATION"
!+                      Proc. Chinese-German Joint Symp.
!+                      on Hydraulics and Ocean Engineering.
!+                      Darmstadt, Germany, Technische Universitat
!+                      Darmstadt, 391-400.
!reference  ARDHUIN ET AL. (2010) :
!+                     "Semiempirical Dissipation Source Functions for
!+                      Ocean Waves. Part I: Definition, Calibration,
!+                      and Validation". JPO, VOL 40, PP 1917-1941.
!history  A. VILLEFER (LNHE)
!+        28/09/2023
!+        V8P4 
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| F              |-->| DIRECTIONAL SPECTRUM
!| NF             |-->| NUMBER OF FREQUENCIES
!| NDIRE          |-->| NUMBER OF DIRECTIONS
!| NPOIN2         |-->| NUMBER OF POINTS IN 2D MESH
!| TSDER          |<->| DERIVED PART OF THE SOURCE TERM CONTRIBUTION
!| TSTOT          |<->| TOTAL PART OF THE SOURCE TERM CONTRIBUTION
!| F_INT          |<--| WORK TABLE
!| UORB           |<--| WORK TABLE
!| XK             |-->| DISCRETIZED WAVE NUMBER
!| COSWD          |-->| COS OF THE DIFFERENCE BETWEEN WIND DIR. AND THETA
!| USTAR          |-->| WIND FRICTION VELOCITY (m/s)
!| Z0M            |-->| AERODYNAMIC ROUGHNESS LENGTH (m)
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!

      USE DECLARATIONS_TOMAWAC, ONLY : DEUPI, GRAVIT, ROAIR, ROEAU,
     &                    FREQ, DFREQ

!
      USE INTERFACE_TOMAWAC, EX_QDISWELL => QDISWELL
      USE ST4TOOL, ONLY : FWTABLE,SIZEFWTABLE, DELAB, ABMIN
      IMPLICIT NONE
!
!.....VARIABLES IN ARGUMENT
!     """"""""""""""""""""
      INTEGER, INTENT(IN)   ::  NF    , NDIRE , NPOIN2
      DOUBLE PRECISION, INTENT(IN)   :: F(NPOIN2,NDIRE,NF),
     & XK(NPOIN2,NF), USTAR(NPOIN2), Z0M(NPOIN2),
     & COSWD(NPOIN2,NDIRE)
      DOUBLE PRECISION, INTENT(INOUT):: TSTOT(NPOIN2,NDIRE,NF)
      DOUBLE PRECISION, INTENT(INOUT):: TSDER(NPOIN2,NDIRE,NF)
      DOUBLE PRECISION, INTENT(INOUT):: F_INT(NPOIN2),UORB(NPOIN2),
     & CTTAB(NPOIN2),CVTAB(NPOIN2), FWUORB(NPOIN2)
!
!.....LOCAL VARIABLES
!     """""""""""""""""
      INTEGER  JP , JF , IP , IND
      DOUBLE PRECISION AUX1, AUX2, DTETAR, CV, CT,
     & RE, RE_C, NU_AIR, Z0VIS, Z0NOZ, ZORB, XI, DELI1,
     & DELI2, SWELLF1, SWELLF2, SWELLF3, ZZ0RAT, FW,
     & SWELLF4, SWELLF5, SWELLF6, SWELLF7, DTURB,SIG2,
     & HFTSWELLF6, FACM1_NU_AIR, BETAF, SMOOTH, SQRTVIS,
     & FAC_NU_AIR
!
      SWELLF1 = 0.66D0    ! s_1
      SWELLF2 = -0.018D0  ! s_2
      SWELLF3 = 0.022D0   ! s_3
      SWELLF4 = 1.5D5     ! Re_C
      SWELLF5 = 1.2D0     ! s_5
      SWELLF6 = 0.D0      ! s_6
      SWELLF7 = 3.6D5     ! s_7
      NU_AIR = 1.4D-5     ! Kinematic viscosity of air (m2/s)
      ZZ0RAT = 0.04D0     ! parameter R_0,rat
      CV=SWELLF5*ROAIR/ROEAU*2.D0 ! pre calculation of the S_out,visc coef
      CT=SWELLF1*ROAIR/ROEAU*16.D0/GRAVIT ! pre calculation of the S_out,turb coef
!
      DTETAR= DEUPI/DBLE(NDIRE)
      HFTSWELLF6 = 1.D0-SWELLF6
      FACM1_NU_AIR = 2.D0/NU_AIR
      FAC_NU_AIR = 0.1D0*NU_AIR
!
      !
      ! Estimation of surface orbital velocity and displacement
      !
      DO IP=1,NPOIN2
        F_INT(IP)  = 0.D0
        UORB(IP)  = 0.D0
      END DO
!
      DO JF=1,NF
        AUX1=DFREQ(JF)*DTETAR
        AUX2=AUX1*(DEUPI*FREQ(JF))**2
        DO JP=1,NDIRE
          DO IP=1,NPOIN2
            F_INT(IP)  = F_INT(IP)  + F(IP,JP,JF)*AUX1
            UORB(IP)   = UORB(IP)   + F(IP,JP,JF)*AUX2
          END DO
        END DO
        !  At this point UORB and F_INT are the variances of the orbital velocity and surface elevation
      END DO
!
      DO IP=1,NPOIN2
        UORB(IP)  = 2.D0*SQRT(UORB(IP))                          ! significant orbital amplitude
        F_INT(IP) = 4.D0*SQRT(F_INT(IP))                         ! significant wave height (Hs=H_m0)
        RE = FACM1_NU_AIR*UORB(IP)*F_INT(IP)                     ! Reynold number
        RE_C = SWELLF4*(4.D0/MAX(F_INT(IP),0.001D0))**HFTSWELLF6 ! Reynold critical number
        SMOOTH=0.5D0*TANH((RE-RE_C)/SWELLF7)                     ! Weight param for swell damping between viscous and turbulent boundary layer
        CTTAB(IP)=(0.5D0+SMOOTH)*CT                              ! Weight times coef for turbulent boundary layer
        CVTAB(IP)=(0.5D0-SMOOTH)*CV                              ! Weight times coef for viscous boundary layer
!       Calculation of the friction coef from Grant and Madsen theory (ZZ0RAT is a parameter)
        Z0VIS = FAC_NU_AIR/MAX(USTAR(IP),0.0001D0)
        Z0NOZ = MAX(Z0VIS,ZZ0RAT*Z0M(IP))
        ZORB  = F_INT(IP)/Z0NOZ/2.D0 ! because AORB = F_INT/2.D0
        XI = (DLOG10(MAX(ZORB,3.0D0))-ABMIN)/DELAB
        IND  = MIN (SIZEFWTABLE-1, INT(XI))
        DELI1= MIN (1.D0 ,XI-FLOAT(IND))
        DELI2= 1.D0 - DELI1
        FW= FWTABLE(IND)*DELI2+FWTABLE(IND+1)*DELI1
        FWUORB(IP) = FW*UORB(IP)
      END DO
!     Ideally, USTAR in DTURB should be substituted for USTAR_PRIME function of the wavelength.
!     This is easily done in WW3 and WAM because S_out is calculated in the same file as S_input.
!     Hopefully, swell wavelengths are not so much affected by the sheltering effect 
!     so USTAR=USTAR_PRIME for these wavelengths.
      DO JF=1,NF
        SQRTVIS=SQRT(2*NU_AIR*FREQ(JF)*DEUPI)
        SIG2=(DEUPI*FREQ(JF))**2
        DO JP=1,NDIRE
          DO IP=1,NPOIN2
            DTURB = FWUORB(IP)+(SWELLF3
     &      + SWELLF2*COSWD(IP,JP))*USTAR(IP)
            BETAF = - CVTAB(IP)*XK(IP,JF)*SQRTVIS
     &      - CTTAB(IP)*DTURB*SIG2
            TSTOT(IP,JP,JF) = TSTOT(IP,JP,JF) + BETAF*F(IP,JP,JF)
            TSDER(IP,JP,JF) = TSDER(IP,JP,JF) + BETAF
          END DO
        END DO
      END DO
!
      RETURN
      END

