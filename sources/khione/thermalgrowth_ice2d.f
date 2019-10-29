!                    ************************
                   SUBROUTINE THERMALGROWTH_ICE2D
!                    ************************
!
     &(NPOIN,U,V,H,TW,KNP,ANP,NPARELM,ICEREGION,NELEM,NODE1,NODE2,NODE3,
     & NTOTALPARCELS,THIPS,THIPF,EP,TINTVL,AREAP,PMS,PMF,ICETYPEP,TISP,
     & TIPP,UM,ISBORDER,THIFEMS,THIFEMF,THIFEM,ANFEM,JAMFEM,
     & XP,YP,UPX,UPY,TAIR,AT,MARDAT,MARTIM,
     & HPX,HPY,THI0P,IDELTA,PM,
     & IPBOOM,ICEORGP,NSORT,
     & NPOUT,STRFX,STRFY,SIGXX,SIGYY,SIGXY,UPXW,UPYW,HHPK,THIP,DUDXT,
     & DUDYT,DVDXT,DVDYT,DUDYDVDXT,KSTRESSSTATE,XP0,YP0,UPX0,UPY0)

       USE DECLARATIONS_KHIONE,ONLY: EF,RHOICE,ALP,HIA,LH_ICE,TC_S,TC_BI
       IMPLICIT NONE
       INTEGER,INTENT(IN) :: NPOIN,NELEM,
     &                       NODE1(NELEM),NODE2(NELEM),NODE3(NELEM),
     &                       MARDAT(3),MARTIM(3)
       INTEGER,INTENT(INOUT) :: ICEREGION(NPOIN),NTOTALPARCELS,
     &                          ISBORDER(NPOIN),JAMFEM(NPOIN)
       INTEGER, INTENT(INOUT) :: KNP,ICETYPEP(KNP),ICEORGP(KNP),
     & IPBOOM(KNP),IDELTA(KNP),NPOUT(KNP),
     &                        NPARELM(KNP),NSORT(KNP),KSTRESSSTATE(KNP)
       DOUBLE PRECISION,INTENT(IN):: U(NPOIN),V(NPOIN),H(NPOIN),
     &                               TW(NPOIN),TAIR(NPOIN),
     &                               TINTVL,AT
       DOUBLE PRECISION,INTENT(INOUT):: THIPS(KNP),THIPF(KNP),EP(KNP),
     &                                 PMS(KNP),PMF(KNP),TISP(KNP),
     &                                 TIPP(KNP),UM(KNP),THIFEMS(NPOIN),
     &                                 THIFEMF(NPOIN),THIFEM(NPOIN),
     &                                 ANFEM(NPOIN),XP(KNP),YP(KNP),
     &                                 AREAP(KNP),UPX(KNP),UPY(KNP),
     & HPX(KNP),HPY(KNP),ANP(KNP),THI0P(KNP),PM(KNP),
     & STRFX(KNP),STRFY(KNP),SIGXX(KNP),SIGYY(KNP),SIGXY(KNP),UPXW(KNP),
     & UPYW(KNP),HHPK(KNP),THIP(KNP),DUDXT(KNP),
     & DUDYT(KNP),DVDXT(KNP),DVDYT(KNP),DUDYDVDXT(KNP),XP0(KNP),YP0(KNP)
     & ,UPX0(KNP),UPY0(KNP)

       INTEGER K,NIE,K1,K2,K3,KBB
       DOUBLE PRECISION TWAVE,TAAVE,HWI,DH,VELMAG,HS1,HIN,THIPS0,THIPF0,
     &                  VELMAG1,VELMAG2,VELMAG3,ETHI,HAVE,HF1,TA,EPFEM

       DO 10 K = 1, KNP
          NIE=NPARELM(K)
          IF (NIE.EQ.0) GO TO 10
          K1 = NODE1(NIE)
          K2 = NODE2(NIE)
          K3 = NODE3(NIE)

          TWAVE=(TW(K1) + TW(K2) + TW(K3) )/3.0
          TAAVE=(TAIR(K1) + TAIR(K2) + TAIR(K3) )/3.0
          TA = TAAVE
          IF (TWAVE.GT.0.0) THEN
             HAVE=(H(K1) + H(K2) + H(K3))/3.0
             VELMAG1 = SQRT(U(K1) ** 2 + V(K1) **2)
             VELMAG2 = SQRT(U(K2) ** 2 + V(K2) **2)
             VELMAG3 = SQRT(U(K3) ** 2 + V(K3) **2)
             VELMAG = (VELMAG1 + VELMAG2 + VELMAG3) / 3.0
             DH = 2*HAVE
             CALL FHC_ICE2D(HWI,DH,VELMAG,TWAVE)
          ELSE
            HWI = 0.0
          END IF

          IF (ICETYPEP(K).EQ.0) THEN
            !MOOVING PARCEL ALSO PARCELS WHICH ARE
            HS1 = 0.0
            HIN = 0.0
            THIPS0 = THIPS(K)
            THIPF0 = THIPF(K)

            CALL GROWTH_ICE2D
     &        (TWAVE,TAAVE,THIPS(K),HS1,THIPF(K),HIN,HWI,TINTVL,EP(K),
     &          AT,MARDAT,MARTIM)

            PMS(K)  = THIPS(K) * AREAP(K) * ANP(K) * RHOICE
            PMF(K)  = THIPF(K) *(1.0 - EF) * AREAP(K) * ANP(K) * RHOICE
            UM(K) = (PMS(K) + PMF(K)) / AREAP(K)
            IF (THIPS(K)+THIPF(K).LE.1.0E-5) THEN
               XP0(K) = -100000.0
               XP(K) = -100000.0
               UPX(K) = 0.0
               UPY(K) = 0.0
            END IF

          ELSEIF (ICETYPEP(K).EQ.1) THEN !PARCELS STOOPED BY FREEZING OR
            HS1 = 0.0
            HF1 = 0.0

            PMS(K) = PMS(K) + PMF(K)
            PMF(K) = 0
            THIPS(K) = PMS(K)/(ANP(K)*RHOICE* AREAP(K))
            THIPF(K)=0
            EP(K) = 1.0 - ANP(K)

            ETHI = TISP(K)/(AMAX1(ANP(K),1.0E-6))
            TIPP(K) = THIPS(K) - ETHI
            IF (TIPP(K).LT.0) THEN
                TIPP(K) = 0
                EP(K) = 1.
            ENDIF

            CALL GROWTH_ICE2D
     &            (TWAVE,TAAVE,TISP(K),HS1,HF1,TIPP(K),HWI,TINTVL,EP(K),
     &             AT,MARDAT,MARTIM)

            THIPS(K) = (TISP(K)+(1.0-EP(K))*TIPP(K))/ANP(K)
            THIPF(K) = 0.0

            UM(K) = RHOICE*(THIPS(K)+(1.0-EF)*THIPF(K))*ANP(K)
            PMS(K) = UM(K) * AREAP(K)
            PMF(K) = 0.0
		          IF (THIPS(K)+THIPF(K).LE.1.0E-5) THEN
               XP0(K) = -100000.0
               XP(K) = -100000.0
               UPX(K) = 0.0
               UPY(K) = 0.0
            END IF
          ENDIF
 10	CONTINUE

!C..	CHECK IF THERE IS ANY PARCEL TO BE REPLACED
      KBB=0

      DO K = 1, KNP
         IF(XP(K).EQ.-100000.) THEN
            KBB=KBB+1
         END IF
      END DO
!C---  NEW PARCEL CHAIN
      IF (KBB.GT.0) THEN
          CALL REPLACE_ICE2D
     &(KBB,KNP,XP,YP,UPX,UPY,HPX,HPY,UM,ANP,THI0P,THIPS,THIPF,IDELTA,PM,
     & IPBOOM,PMS,PMF,AREAP,ICETYPEP,ICEORGP,NPARELM,EP,TISP,TIPP,NSORT,
     & NPOUT,STRFX,STRFY,SIGXX,SIGYY,SIGXY,UPXW,UPYW,HHPK,THIP,DUDXT,
     & DUDYT,DVDXT,DVDYT,DUDYDVDXT,KSTRESSSTATE,XP0,YP0,UPX0,UPY0)
          NTOTALPARCELS = NTOTALPARCELS - KBB
      END IF
      CALL HEAP_ICE2D(XP,KNP,NSORT)

      DO 20 K = 1, NPOIN
          IF (ISBORDER(K).EQ.0) GO TO 20
          IF (TW(K).GT.0.0) THEN
              VELMAG = SQRT(U(K) ** 2 + V(K) **2)
              DH = 2*H(K)
              CALL FHC_ICE2D(HWI,DH,VELMAG,TW(K))
          ELSE
              HWI = 0.0
          END IF
          HS1 = 0.0
          HIN = 0.0
          EPFEM = 0.0
          CALL GROWTH_ICE2D(TW(K),TAIR(K),THIFEMS(K),HS1,THIFEMF(K),
     &         HIN,HWI,TINTVL,EPFEM,AT,MARDAT,MARTIM)
          THIFEM(K) = THIFEMS(K) + THIFEMF(K)
          IF (THIFEM(K).LE.0.0) THEN
             THIFEMS(K) = 0.0
             THIFEMF(K) = 0.0
             THIFEM(K) = 0.0
             ANFEM(K) = 0.0
             ISBORDER(K) = 0
             JAMFEM(K) = 0
             ICEREGION(K) = 0
          ENDIF
 20   CONTINUE

      RETURN

!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      CONTAINS
!
!-----------------------------------------------------------------------
!
        SUBROUTINE GROWTH_ICE2D
     &   (TWAT,TA1,H1,HS1,HF,HIN,HWI,TINTVL,PORINI,AT,MARDAT,MARTIM)
        USE DECLARATIONS_KHIONE,ONLY: RHOW,RHOICE,EF,TMELT
        USE EXCHANGE_WITH_ATMOSPHERE, ONLY: LEAP,DAYNUM
!        USE DECLARATIONS_TELEMAC2D,ONLY: AT,MARDAT,MARTIM

        IMPLICIT NONE
        INTEGER, INTENT(IN) :: MARDAT(3),MARTIM(3)
        DOUBLE PRECISION,INTENT(IN) :: TWAT,TA1,TINTVL,PORINI,AT
        DOUBLE PRECISION,INTENT(INOUT) :: H1,HS1,HF,HIN,HWI
        DOUBLE PRECISION :: PI,ROF,ROIN,TW1,DH,DECAY,PHPS,PCL,PRI,PPS
        DOUBLE PRECISION DN,DAY,DAYREEL,NDAYS,DTHR,T1,T2
        INTEGER IYEAR,IMONTH,IDAY,IHOUR,IMIN,ISEC,IW

        PI  = 4.D0*ATAN(1.D0)
        PHPS = 0.0
        IW = 1
        IYEAR  = MARDAT(1)
        IMONTH = MARDAT(2)
        IDAY   = MARDAT(3)
        IHOUR  = MARTIM(1)
        IMIN   = MARTIM(2)
        ISEC   = MARTIM(3)

  !     DAY NUMBER, ORBITAL CORRECTION
        DAY = DAYNUM(IYEAR,IMONTH,IDAY,IHOUR,IMIN,ISEC)
     &          + FLOOR(AT/86400.D0)            ! DAY FROM JAN.1
        NDAYS = 365.D0 + REAL(LEAP(IYEAR))
        DAYREEL = MODULO(DAY, NDAYS)        ! DAY NUMBER IN DATE
  !
        DN = DAY       ! INT # OF DAYS FROM JAN 1 = DAYREEL
        DTHR = TINTVL / 3600.0

        T1 = IHOUR + MODULO(AT,86400.D0)/3600.D0
        T2 = T1 + DTHR
        CALL SOLAR2(DN,T1,T2,PCL,PRI,PPS,IW)
        PHPS = PHPS / DTHR

        ROF = RHOICE * (1.0 - EF) + RHOW * EF
        ROIN = RHOICE * (1.0 - PORINI) + RHOW * PORINI

        DH = 0.0
        IF ( TWAT.LT.TMELT) THEN
          TW1 = TMELT
        ELSE
          TW1 = TWAT
        END IF

       IF (TA1.LT.TMELT) THEN
!      C F.D FORMULATION FOR SUBSEQUENT GROWTH, TA < TMELT
         DH = (HIA*(TMELT-TA)+ALP-PHPS)/(H1*HIA/TC_BI+1.0+HS1*HIA/TC_S)
     &         *TINTVL/RHOICE/LH_ICE
         IF (DH.LT.0.0) THEN
           DH = 0.0
         ELSEIF (DH.LT.HIN*PORINI ) THEN
           DH = DH / PORINI
           H1 = H1 + DH
           HIN = HIN - DH
         ELSEIF (DH.LT.HIN*PORINI+HF*EF) THEN
           DH = DH - HIN * PORINI
           DH = DH / EF
           H1 = H1 + HIN + DH
           HIN = 0.0
           HF = HF - DH
         ELSE
           DH = DH - HIN * PORINI - HF * EF
           H1 = H1 + HIN + HF + DH
           HIN = 0.0
           HF = 0.0
         END IF
       END IF


!      C MELTING AT TOP SURFACE, TA1 > TMELT
       IF (TA1.GT.TMELT) THEN
              DH = (ALP - PHPS - HIA * (TA - TMELT))*TINTVL
     &              / (RHOICE*LH_ICE)
              IF (DH.GT.0.0) DH = 0.0
              IF (H1.GT.ABS(DH)) THEN
                H1 = H1 + DH
                DH = 0.0
              ELSEIF (H1+HIN*(1-PORINI).GT.ABS(DH)) THEN
                 DH = DH + H1
                 HIN = HIN + DH / (1.0 - PORINI)
                 H1 = 0.0
                 DH = 0.0
              ELSEIF (H1+HIN*(1.0-PORINI)+HF*(1.0-EF).GT.ABS(DH)) THEN
                 DH = DH + H1 + HIN * (1.0 - PORINI)
                 HF = HF + DH / (1.0 - EF)
                 H1 = 0.0
                 HIN = 0.0
                 DH = 0.0
              ELSE
                 H1 = 0.0
                 HIN = 0.0
                 HF = 0.0
                 DH = 0.0
              ENDIF
       ENDIF

!      C MELTING FROM BOTTOM, TW1 > TMELT
       IF (TW1.GT.TMELT) THEN
              DECAY = HWI * (TW1 - TMELT) * TINTVL / (RHOICE * LH_ICE)
              IF (DECAY.LT.HF*(1.0-EF)) THEN
                HF = HF - DECAY / (1.0 - EF)
                DECAY = 0.0
              ELSEIF (DECAY.LT.HIN*(1.0-PORINI)+HF*(1.0-EF)) THEN
                DECAY = DECAY - HF * (1.0 - EF)
                HIN = HIN - DECAY / (1.0 - PORINI)
                HF = 0.0
                DECAY = 0.0
              ELSEIF (DECAY.LT.H1+HIN*(1.0-PORINI)+HF*(1.0-EF)) THEN
                DECAY = DECAY - HIN*(1.0-PORINI) - HF*(1.0-EF)
                H1 = H1 - DECAY
                HF = 0.0
                HIN = 0.0
                DECAY = 0.0
              ELSE
                H1 = 0.0
                HIN = 0.0
                HF = 0.0
                DECAY = 0.0
              END IF
       END IF

       IF (H1.LE.0.0) H1 = 0.0



        RETURN
        END SUBROUTINE GROWTH_ICE2D

!-----------------------------------------------------------------------
!
        SUBROUTINE SOLAR2
     &                  (DN,T1,T2,PHCL,PHRI,PHPS,IW)
!
!***********************************************************************
!
!brief
!+
!
!history  F. HUANG (CLARKSON U.) AND S.E. BOURBAN (HRW)
!+        19/11/2016
!+        V7P2
!+        INITIAL DEVELOPMENTS
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| DN      |-->| CURRENT TIME
!| T1      |-->| STARTING HOUR FOR SOLAR RADIATION CALCULATION (HRS)
!| T2      |-->| ENDING HOUR FOR SOLAR RADIATION CALCULATION (HRS)
!| PHCL    |-->|
!| PHRI    |-->|
!| PHPS    |-->|
!| IW      |-->|
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_KHIONE, ONLY: PHID,ALSM,ALLM,
     &  SIO,ETADIR,ALBE,ZH
      USE METEO_KHIONE, ONLY:ALPHSD,ALPHRD
      USE DECLARATIONS_WAQTEL, ONLY :NEBU
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER         , INTENT(IN)    :: IW
      DOUBLE PRECISION, INTENT(IN)    :: DN,T1,T2
      DOUBLE PRECISION, INTENT(INOUT) :: PHCL,PHRI,PHPS
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
      DOUBLE PRECISION :: PI
      DOUBLE PRECISION :: AA,ALPHA,ALPHR,ALPHS,ALHA
      DOUBLE PRECISION R,BB,AMO,AM,CR,DELTA,EO,ET,HRIS,HSS,
     &  PAPO,PHISO,PHRR,PHS,RHS1,RHS2,SIA,ALR,HS1,HS2,HSET
!
!-----------------------------------------------------------------------
!
! DN = THE NUMBER OF DAYS FROM JAN. 1 (INPUT)
! PHID = THE LATITUDE, DEGREES, NORTH (+), SOUTH (-), (*.PAR FILE)
! DELTA = SOLAR DECLINATION OF THE SUN;
! HSS = LOCAL HOUR ANGLE OF THE SUNSET, RADIANS;
! HSR = LOCAL HOUR ANGLE OF THE SUNRISE, RADIANS;
! ALMST = LOCAL MEAN SOLAR TIME IN HRS;
! ALST = STANDARD TIME OF THE TIME ZONE, IN HRS, COUNTED FROM MIDNIGHT, 0-24.0;
! ALSM = LONGITUDE OF THE STANDARD MERIDEAN, IN DEGREE; (*.PAR FILE)
! ALLM = LONGITUDE OF THE LOCAL MERIDEAN, IN DEGREES; (*.PAR FILE)
! ETA = -1, FOR WEST; + FOR EAST; (*.PAR FILE)
! ZH = ELEVATION ABOVE SEA LEVEL, M. (*.PAR FILE)
! ALPHSD = SUN EXIT ANGLE, 180 FOR HORIZONTAL; (*.PAR FILE)
! ALPHRD = SUN EMISION ANGLE, 0 DEGREE FOR HORIZONTAL; (*.PAR FILE)
! NM = NUMBER OF MONTH
! ND = DAY NUMBER IN THE DATE
! T1 = STARTING HOUR FOR SOLAR RADIATION CALCULATION, HRS (INPUT)
! T2 = ENDING HOUR FOR SOLAR RADIATION CALCULATION, HRS (INPUT)
! CC = CLOUD COVER, IN THENTHS, 0-10
!
!-----------------------------------------------------------------------
!
      PI  = 4.D0*ATAN(1.D0)
!      CC = NEBU    ! cloud

!  LOCAL GEOGRAPHIC LATITUDE, CONVERT TO RADIANS
      PHS = PHID * PI / 180.  ! LATITUDE
      ALPHS = ALPHSD * PI / 180.  ! EXIT ANGLE, RADIANS
      ALPHR = ALPHRD * PI / 180.  ! EMISSION ANGLE, RADIANS

!  COOPER 1969 SOLAR DECLINATION, IN RADIANS  (4.6)
      DELTA = 23.45 * PI / 180. * SIN(360.*(284.+DN) / 365. * PI / 180.)

!  DIFFERENCE BETWEEN TRUE SOLAR TIME AND MEAN SOLAR TIME
      R = 2. * PI * (DN - 1.) / 365.   ! (4.3)
!  DUFFIE AND BECKMAN 1959, ECCENTRICITY CORRECTION FACTION OF THE EARTH ORBIT
      EO = 1. + 0.033 * COS(2. * PI / 365. * DN)  ! (4.5)
!  EQUATION OF TIME, IN HRS  (4.2)
      ET = 3.8197 * (0.000075 + 0.001868 * COS(R) - 0.032077 * SIN(R)
     &     -0.014615 * COS(2. * R) - 0.04089 * SIN(2. * R))

!  HOUR ANGLE AT SUNRISE, RADIANS  (4.9)
      HSS = ACOS( -TAN(PHS) * TAN(DELTA) )
      IF (HSS.LT.0.0) THEN
         HSS=-HSS
      ENDIF
!  SUN SET, HRS  (4.11)
      HSET = 12. + HSS * 12. / PI - (PI - ALPHS) / PI * 12.0
!  SUN RISE, HRS  (4.10)
      HRIS = 12. - HSS * 12. / PI + ALPHR / PI * 12.0
!  CALCULATE HOUR ANGLE, TIME CORRECTION  (4.4)
      HS1 = T1 - ETADIR / 15. * (ALSM - ALLM) + ET  ! HOURS
      RHS1 = (12. - HS1) * PI / 12.   ! RADIANS
      HS2 = T2 - ETADIR / 15. * (ALSM - ALLM) + ET  ! HOURS
      RHS2 = (12. - HS2) * PI / 12.   ! RADIANS
!  RHS1/RHS2 IS # OF RADIANS OFF OF NOON, + BEFORE, - AFTER

! =========NET SOLAR RADIATION, PHPS

      PHCL = 0.0  ! CLEAR SKY SOLAR RADIATION
      PHRI = 0.0  ! INCL. CLOUD EFFECTS, IF ANY
      PHPS = 0.0  ! NET SOLAR, AFTER REFLECTION AT EARTH SURFACE

!  NO SUN, BEFORE SUNRISE OR AFTER SUNSET
      IF (HS1.GT.HSET.AND.HS2.GT.HSET) THEN
         RETURN
      ENDIF
      IF (HS1.LT.HRIS.AND.HS2.LT.HRIS) THEN
         RETURN
      ENDIF

      IF (HS1.LT.HRIS .AND. HS2.GT.HRIS) THEN
         RHS1=(12.-HRIS)*PI/12.
         HS1=HRIS
      ENDIF
      IF (HS2.GT.HSET.AND.HS1.LT.HSET) THEN
         RHS2=(12.0-HSET)*PI/12.
         HS2=HSET
      ENDIF

!  AVERAGE SOLAR TIME ANGLE
      ALHA = (RHS1 + RHS2) / 2.  ! RADIANS
!  TOTAL SOLAR RADIATION T1 TO T2, PER UNIT AREA, (4.13)-RADIANS, (4.14)-HOURS
      PHISO = 12./PI*SIO*EO*((RHS1-RHS2)*SIN(DELTA)*SIN(PHS)+
     &        (SIN(RHS1)-SIN(RHS2))*COS(DELTA)*COS(PHS))

      SIA = SIN(DELTA) * SIN(PHS) + COS(DELTA) * COS(PHS) * COS(ALHA)
!     LINE ABOVE -- (4.7)
      ALPHA = ASIN( SIA ) * 180. / PI  ! CONVERT TO DEGREES

      AMO = 1. / (SIA + 0.15 * (ALPHA + 3.885) ** (-1.253))  ! (4.17)
      PAPO = EXP(-0.0001184 * ZH)  ! (4.18)
      AM = AMO * PAPO  ! (4.16)
      AM = 0.99 - 0.17 * AM  ! (4.15)
      PHCL = AM * PHISO  ! ENERGY FLUX, REACHING GROUND UNDER CLEAR SKY

      IF (PHCL.LT.0.0) PHCL=0.0
      PHRI = PHCL * ( 1. - 0.0065 * NEBU **2. )  ! (4.19)
!  SOLAR RADIATION REACHING THE EARTH UNDER CLOUDY SKIES (ABOVE)

      IF (IW.EQ.0) THEN  ! IF ALBE = 0, "OPEN WATER" CONDITIONS
        IF (PHCL.EQ.0.) THEN
         PHRR=0.
        ELSE  ! ESTIMATE REFLECTIVITY OF OPEN WATER SURFACE
         CR = AMAX1(1. - PHRI / PHCL,0.0)  ! (4.25) - CLOUDINESS RATIO
         AA = 2.2 + CR ** 0.7 / 4.0 - (CR ** 0.7 - 0.4) ** 2 / 0.16
         BB = -1.02 + CR ** 0.7 / 16. + (CR ** 0.7 - 0.4) ** 2 / 0.64
         ALR = AA * ALPHA ** BB ! ESTIMATE OPEN WATER ALBEDO (4.22-4.24)
         PHRR = ALR * PHRI  ! AMOUNT OF SOLAR RADIATION REFLECTED
        ENDIF

!  USE THE ALBEDO SPECIFIED TO INCLUDE REFLECTIVE EFFECTS OF ICE PRESENT
      ELSE
         PHRR = ALBE * PHRI  ! (4.20)
         IF (PHCL.EQ.0.) PHRR=0.
      ENDIF

      PHPS = PHRI - PHRR  ! NET SOLAR RADIATION BETWEEN T1-T2, (4.20)

      RETURN
      END SUBROUTINE SOLAR2

!---------------------------------------------------------

      END SUBROUTINE THERMALGROWTH_ICE2D
