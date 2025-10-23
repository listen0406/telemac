!> @brief Module containing all subroutines to deal with the physics
!!        of thermal exchanges, at a node level.
!!        To be joined up with THERMAL_WAQTEL.
      MODULE THERMAL_KHIONE
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
      PRIVATE
      PUBLIC :: THERMAL_FLUXES,WATERICE_HEAT_COEF,ICOVER_GROWTH,LEAP,
     &          DAYNUM
!
!=======================================================================
!
!       1) THERMAL FLUXES
!
      CONTAINS
!
!=======================================================================
!
!> @brief
!!
!! @param[in]     TAIR     AIR TEMPERATURE
!! @param[in]     TWAT     WATER TEMPERATURE
!! @param[in]     TFRZ     FREEZING TEMPERATURE
!! @param[in]     TDEW     DEWPOINT TEMPERATURE
!! @param[in]     CC       CLOUD COVER
!! @param[in]     VISB     VISIBILITY
!! @param[in]     WIND     WIND SPEED EFFECT ON ICE
!! @param[in]     PLUIE    RAIN
!! @param[in]     SNOW
!! @param[in]     INC_SNOW
!! @param[in,out] SUMPH    NET SUM OF ALL THERMAL FLUXES
!! @param[in,out] PHCL     SOLAR RAD (FLUX) REACHING SURFACE, UNDER CLEAR SKY
!! @param[in,out] PHRI     SOLAR RAD (FLUX) REACHING SURFACE, UNDER CLOUDY SKY
!! @param[in,out] PHPS     NET SOLAR RADIATION (FLUX) AFTER REFLEXION
!! @param[in,out] PHIB     EFFECTIVE BACK RADIATION (OPEN WATER OR ICE)
!! @param[in,out] PHIE     EVAPORATIVE HEAT TRANSFER
!! @param[in,out] PHIH     CONVECTIVE HEAT TRANSFER
!! @param[in,out] PHIP     HEAT TRANSFER DUE TO PRECIPITATION
!! @param[in]     DT       TIME STEP
!! @param[in]     AT       CURRENT TIME
!! @param[in]     MARDAT   DATE (YEAR, MONTH,DAY)
!! @param[in]     MARTIM   TIME (HOUR, MINUTE,SECOND)
!! @param[in]     LAMBD0   LATITUDE OF ORIGIN POINT (KEYWORD, IN DEGREES)
!! @param[in]     CICE     EXCHANGES WITH OPEN WATER (0) OR ICE COVER (1)
      SUBROUTINE THERMAL_FLUXES
     &(TAIR,TWAT,TFRZ,TDEW,CC,VISB,WIND,PLUIE,SNOW,INC_SNOW,SUMPH,PHCL,
     & PHRI,PHPS,PHIB,PHIE,PHIH,PHIP,DT,AT,MARDAT,MARTIM,LAMBD0,
     & CICE)
!
      USE DECLARATIONS_KHIONE,      ONLY: LH_ICE,CP_ICE,
     &  LIN_WATAIR,CST_WATAIR,LIN_ICEAIR,CST_ICEAIR,
     &  COEF_PHIB,COEF_PHIE,COEF_PHIH,COEF_PHIP,SGMA,
     &  CP_EAU, ATMOEXCH, BULKF
      USE METEO_TELEMAC,            ONLY: WINDZ
      USE MODZ_AEROBULKS, ONLY : AEROBULK_MODEL
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      LOGICAL, INTENT(IN)             :: INC_SNOW
      INTEGER, INTENT(IN)             :: MARDAT(3),MARTIM(3),CICE
!
      DOUBLE PRECISION, INTENT(IN)    :: TWAT,TFRZ
      DOUBLE PRECISION, INTENT(IN)    :: TAIR,TDEW,CC,VISB,WIND,PLUIE
      DOUBLE PRECISION, INTENT(IN)    :: DT,AT,SNOW
      DOUBLE PRECISION, INTENT(INOUT) :: SUMPH,PHCL,PHRI
      DOUBLE PRECISION, INTENT(INOUT) :: PHPS,PHIB,PHIE,PHIH,PHIP
      DOUBLE PRECISION, INTENT(IN)    :: LAMBD0
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     DAY NUMBER, ORBITAL CORRECTION
      INTEGER IYEAR,IMONTH,IDAY,IHOUR,IMIN,ISEC
      INTEGER NDLT,I
!
      DOUBLE PRECISION DN, DAY,NDAYS,DTHR
!
      DOUBLE PRECISION PHBA,PHBC,PHBR,PHBW
      DOUBLE PRECISION ES1,EA1,EPINA,AKN,VA,ASV
      DOUBLE PRECISION PCL,PRI,PPS,TAK,TSK,TDK
      DOUBLE PRECISION T1,T2,T10,T20
      DOUBLE PRECISION ZT,ZU
      DOUBLE PRECISION T_ZT(1,1), SST(1,1), HUM_ZT(1,1)
      DOUBLE PRECISION U_ZU(1,1),V_ZU(1,1), SLP(1,1)
      DOUBLE PRECISION QL(1,1), QH(1,1), TAU_X(1,1), TAU_Y(1,1)
      DOUBLE PRECISION EVAP(1,1), T_SS(1,1),RAD_SW(1,1), RAD_LW(1,1)
!
!-----------------------------------------------------------------------
!
      IYEAR  = MARDAT(1)
      IMONTH = MARDAT(2)
      IDAY   = MARDAT(3)
      IHOUR  = MARTIM(1)
      IMIN   = MARTIM(2)
      ISEC   = MARTIM(3)
!
!-----------------------------------------------------------------------
!
!     PHCL: SOLAR RAD (FLUX) REACHING SURFACE, UNDER CLEAR SKY
!     PHRI: SOLAR RAD (FLUX) REACHING SURFACE, UNDER CLOUDY SKY
!     PHPS: NET SOLAR RAD (FLUX) AFTER REFLECTION
!     PHIB: BACK RADIATION HEAT TRANSFER
!     PHIE: EVAPORATIVE HEAT TRANSFER
!     PHIH: CONVECTIVE HEAT TRANSFER
!     PHIP: HEAT TRANSFER DUE TO PRECIPITATION
      SUMPH = 0.D0
!
!-----------------------------------------------------------------------
!
!     DAY NUMBER, ORBITAL CORRECTION
      DAY = DAYNUM(IYEAR,IMONTH,IDAY,IHOUR,IMIN,ISEC)
     &    + FLOOR(AT/86400.D0)            ! DAY FROM JAN.1
      NDAYS = 365.D0 + REAL(LEAP(IYEAR))
!
      DN = DAY       ! INT # OF DAYS FROM JAN 1 = MODULO(DAY, NDAYS)
      DTHR = DT / 3600.D0

      PHCL = 0.D0
      PHRI = 0.D0
      PHPS = 0.D0

      PHIB = 0.D0
      PHIE = 0.D0
      PHIH = 0.D0
      PHIP = 0.D0

      ZT = 2.D0
      ZU = 10.D0

!     MSEC = NDAYS * 86400 + IHOUR * 3600 + IMIN * 60 + ISEC
!
!     T10 = FRACTION # OF HOURS FROM 0:00 @ CURRENT TIME (TSUM1)
!     T20 = FRACTION # OF HOURS FROM 0:00 AFTER DTHR
!
      T10 = IHOUR + MODULO(AT,86400.D0)/3600.D0
      T20 = T10 + DTHR
      T1  = T10
!
      IF (DTHR.GE.1.D0) THEN  ! IF TIME INTERVAL > 1.0 HR (RARE)
        NDLT = INT(DTHR + 0.001D0)
        DO I = 1,NDLT
          T2 = T1 + 1.D0
          IF (T2.GT.T20) THEN
            CALL SOLAR(DN,T1,T20,CC,PCL,PRI,PPS,CICE,LAMBD0)
            PHCL = PHCL + PCL  ! ADD FRACTION OF HOUR LEFT
            PHRI = PHRI + PRI
            PHPS = PHPS + PPS
            EXIT
          ELSE
            CALL SOLAR(DN,T1,T2,CC,PCL,PRI,PPS,CICE,LAMBD0)
            PHCL = PHCL + PCL  ! ADD HOUR INCREMENTS
            PHRI = PHRI + PRI
            PHPS = PHPS + PPS
          ENDIF
          T1 = T2
        ENDDO
      ELSE
        CALL SOLAR(DN,T10,T20,CC,PCL,PRI,PPS,CICE,LAMBD0)
        PHCL = PHCL + PCL  ! IF TIME INTERVAL A FRACTION OF AN HOUR
        PHRI = PHRI + PRI
        PHPS = PHPS + PPS
      ENDIF
!
      PHPS = PHPS / DTHR  ! NET SOLAR RAD AT SURFACE, W/M^2
!
!-----------------------------------------------------------------------
!
!     LINEAR HEAT TRANSFER FOR AIR-WATER INTERFACE ONLY
!
      IF( ATMOEXCH.EQ.0 ) THEN
        IF(CICE.EQ.1) THEN  ! ICE
          PHIH = CST_ICEAIR + ( TAIR-TFRZ )*LIN_ICEAIR
        ELSE              ! OPEN WATER
          PHIH = CST_WATAIR + ( TAIR-TWAT )*LIN_WATAIR
        ENDIF
        SUMPH = PHPS + PHIH
!
!-----------------------------------------------------------------------
!
!     FULL BUDGET FOR AIR-WATER INTERFACE
!
      ELSEIF( ATMOEXCH.EQ.1 ) THEN
!
        TAK = TAIR + 273.16D0  ! TAK = AIR TEMPERATURE
        TDK = TDEW + 273.16D0  ! TDK = DEW POINT
!
        IF (CICE.EQ.0) THEN
          TSK = TWAT + 273.16D0  ! TSK = WATER TEMP
        ELSE
          TSK = 273.16D0
        ENDIF
!
!       ~~~~~~~~~~~~~~
!       BACK RADIATION
!       ~~~~~~~~~~~~~~
        IF (CICE.EQ.0) THEN
!
!         FOR WATER SURFACE, ES1 FOUND USING WATER TEMP (TSK), (4.32)
          ES1 = 7.95357242D10*EXP((-18.1972839D0*373.16D0/TSK)+
     &          5.02808D0*LOG(373.16D0/TSK)-20242.1852D0*
     &          EXP(-26.1205253D0*TSK/373.16D0)+
     &          58.0691913D0*EXP(-8.039282D0*373.16D0/TSK))
          EA1 = 7.95357242D10*EXP((-18.1972839D0*373.16D0/TDK)+
     &          5.02808D0*LOG(373.16D0/TDK)-20242.1852D0*
     &          EXP(-26.1205253D0*TDK/373.16D0)+
     &          58.0691913D0*EXP(-8.039282D0*373.16D0/TDK))
        ELSE
!
!         FOR ICE SURFACE, ES1 FOUND USING AIR TEMP (TAK), (4.33)
!         USUALLY CONSIDERED WHEN ANFEM(I) > 0.5,
!         MORE ICE THAN WATER AT SURFACE
          ES1 = 5.75185606D10*EXP((-20.947031D0*273.16D0/TAK)-
     &          3.56654D0*LOG(273.16D0/TAK)-2.01889049D0/273.16D0*TAK)
          EA1 = 5.75185606D10*EXP((-20.947031D0*273.16D0/TDK)-
     &        3.56654D0*LOG(273.16D0/TDK)-2.01889049D0/273.16D0*TDK)
        ENDIF
!
!       EMISSIVITY OF ATMOSPHERE = PHBA (INCL. EFFECTS OF CLOUDS)
        IF (TAIR.LT.0.D0) THEN
          ! (4.31) SATTERLUND (1979)
          EPINA = 1.08D0 * (1.D0 - EXP(-EA1 ** (TAK / 2016.D0)))
        ELSE
          ! TK 03-2010 IDSO-JACKSON(1969)
          EPINA = 1.D0-0.261D0*EXP(-0.000777D0*(273.16D0-TAK)**2)
        ENDIF
        ! (4.30)
        PHBC = EPINA * SGMA * TAK ** 4
        ! = ATMOSPHERIC RADIATION UNDER CLOUDY SKY (TELEMAC 2D)
        PHBA = PHBC * (1.D0 + 0.0017D0 * CC **2)
!
!       EMISSIVITY OF RIVER SURFACE = PHBW
        ! (4.29), TSK = WATER TEMP (ALWAYS)
        PHBW = 0.97D0 * SGMA * TSK ** 4

!       REFLECTED LONG WAVE RADIATION = PHBR
        ! (4.36)
        PHBR = 0.03D0 * PHBA
!
!       EFFECTIVE BACK RADIATION
        PHIB = PHBA - PHBR - PHBW
        PHIB = COEF_PHIB*PHIB
!
!       ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!       EVAPORATIVE HEAT FLUX AND CONVECTIVE HEAT FLUX
!       ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

        IF(BULKF) THEN
          U_ZU(1,1) = WIND
          V_ZU(1,1) = 0.D0
          T_ZT(1,1) = TAK
          HUM_ZT(1,1) = TDK
          IF(CICE.EQ.0) THEN
            SST(1,1) = TSK
          ELSE
            SST(1,1) = 0.D0
          ENDIF
          SLP(1,1) = 101325.D0
          RAD_SW(1,1) = PHPS
          RAD_LW(1,1) = PHBA
          CALL AEROBULK_MODEL(1,2,ZT,ZU,SST,T_ZT,
     &         HUM_ZT,U_ZU,V_ZU, SLP,QL,QH,TAU_X,TAU_Y,EVAP,
     &         10,.FALSE.,RAD_SW,RAD_LW,T_SS)
          PHIE = QL(1,1)
          PHIH = QH(1,1)
        ELSE
          IF(CICE.EQ.0) THEN
            AKN = 8.D0 + 0.35D0 * (TWAT - TAIR)
            VA = (2.D0/WINDZ) ** 0.15D0 * WIND
!           WINDZ = HEIGHT WIND VELOCITY IS MEASURED (*.PAR)
!
!           EVAPORATION
            PHIE = -(1.56D0*AKN+6.08D0*VA) * (ES1-EA1)*4.1855D0/8.64D0
            PHIE = COEF_PHIE*PHIE
          ELSE
            AKN = 8.D0 + 0.35D0 * (0.D0 - TAIR)
            VA = (2.D0/WINDZ) ** 0.15D0 * WIND
          ENDIF
!
!         CONDUCTIVE HEAT TRANSFER
          PHIH = (AKN + 3.9D0*VA) * (TAK-TSK)*4.1855D0/8.64D0
          PHIH = COEF_PHIH*PHIH
        ENDIF
!
!       ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!       HEAT TRANSFER DUE TO PRECIPITATION
!       ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        IF(INC_SNOW) THEN
          ASV = SNOW / 3600.D0
        ELSE
          IF (VISB.GE.0.D0.AND.VISB.LT.1.D0) THEN
!           MIN VALUE = 1.0 KM, PHIP = 380.28 W/M^2
            ASV = 78.5D0 / 86400.D0
          ELSE
!           AT VISB = 10 KM, PHIP = 1.604 W/M^2
            ASV = (78.5D0 / 86400.D0) * VISB ** (-2.375D0)
          ENDIF
!
!         NO SNOW
          IF(VISB.LT.1.D-5) THEN ! NO SNOW
            ASV = 0.D0
          ENDIF
        ENDIF
!
!       SNOW FALL
        IF(CICE.EQ.0) THEN
          PHIP = ASV * (CP_ICE * (TAIR - TWAT) - LH_ICE)
        ELSE
          PHIP = 0.D0
        ENDIF
!
!       RAIN FALL
        IF(PLUIE.GT.0.D0) THEN
          ASV = PLUIE/3600.D0
          IF(CICE.EQ.0) THEN   ! WATER
            IF(TAIR.LT.0.D0) THEN
              PHIP = - ASV*CP_EAU*(0.D0 - TWAT) ! HEAT LOSS
            ELSE
              PHIP = - ASV*CP_EAU*(TAIR - TWAT) ! HEAT GAIN
            ENDIF
          ELSE              ! ICE
            IF(TAIR.GT.0) THEN
              PHIP = - ASV*CP_EAU*(TAIR - 0.D0) ! HEAT GAIN
            ELSE
              PHIP = 0.D0
            ENDIF
          ENDIF
        ENDIF
        PHIP = COEF_PHIP*PHIP
!
!       ~~~~~~~~~~~~~~~~~~~~
!       SUMMATION AND OUTPUT
!       ~~~~~~~~~~~~~~~~~~~~
        SUMPH = PHPS + PHIB + PHIE + PHIH + PHIP
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE THERMAL_FLUXES
!
!=======================================================================
!
!> @brief
!!
!! @param[in,out] SRCTI  ICE COVER THICKNESS SOURCE TERM
!! @param[in]     TWAT   WATER TEMPERATURE
!! @param[in]     TMELT  FREEZING POINT OF WATER
!! @param[in]     SUMPH  NET HEAT EXCHANGE FLUX WITH THE ATMOSPHERE
!! @param[in]     THIFEM TOTAL ICE COVER THICKNESS
!! @param[in]     HWI    WATERICE HEAT COEFFICIENT
      SUBROUTINE ICOVER_GROWTH
     &(SRCTI,TWAT,TMELT,SUMPH,THIFEM,HWI)
!
      USE DECLARATIONS_KHIONE, ONLY: RHO_ICE,LH_ICE,TC_BI,LIN_ICEAIR
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN)    :: HWI
      DOUBLE PRECISION, INTENT(IN)    :: TWAT,TMELT,SUMPH
      DOUBLE PRECISION, INTENT(IN)    :: THIFEM
      DOUBLE PRECISION, INTENT(INOUT) :: SRCTI
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
      DOUBLE PRECISION AUX
!
!-----------------------------------------------------------------------
!
      AUX = 1.D0/(RHO_ICE*LH_ICE)
      SRCTI = - AUX*SUMPH/(THIFEM*LIN_ICEAIR/TC_BI + 1.D0)
     &        - AUX*HWI*(TWAT-TMELT)
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE ICOVER_GROWTH
!
!=======================================================================
!
!> @brief Same as SOLRAD within EXCHANGE_WITH_ATMOSPHERE (WAQTEL)
!!        TODO: Combined with SOLAR
!!
!! @param[in]     DN     CURRENT TIME (THE NUMBER OF DAYS FROM JAN. 1)
!! @param[in]     T1     STARTING HOUR FOR SOLAR RADIATION CALCULATION (HRS)
!! @param[in]     T2     ENDING HOUR FOR SOLAR RADIATION CALCULATION (HRS)
!! @param[in]     CC     CLOUD COVER, IN THENTHS, 0-10 (/!\ NOT IN OCTAS)
!! @param[in,out] PHCL   SOLAR RAD (FLUX) REACHING SURFACE, UNDER CLEAR SKY
!! @param[in,out] PHRI   SOLAR RAD (FLUX) REACHING SURFACE, UNDER CLOUDY SKY
!! @param[in,out] PHPS   NET SOLAR RADIATION (FLUX) AFTER REFLEXION
!! @param[in]     CICE   ICE CONDITION, OPEN WATER : 0 ; ICE : 1
!! @param[in]     LAMBD0 LATITUDE OF ORIGIN POINT (NORTH +, SOUTH -, DEGREES)
      SUBROUTINE SOLAR
     &(DN,T1,T2,CC,PHCL,PHRI,PHPS,CICE,LAMBD0)
!
      USE DECLARATIONS_KHIONE, ONLY: ALSM,ALLM,ETADIR,SIO,ALBE
      USE METEO_TELEMAC,       ONLY: MODELZ,ALPHSD,ALPHRD
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER         , INTENT(IN)    :: CICE
      DOUBLE PRECISION, INTENT(IN)    :: CC
      DOUBLE PRECISION, INTENT(IN)    :: DN,T1,T2
      DOUBLE PRECISION, INTENT(INOUT) :: PHCL,PHRI,PHPS
      DOUBLE PRECISION, INTENT(IN)    :: LAMBD0
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION :: PI
      DOUBLE PRECISION :: AA, ALPHA,ALPHR,ALPHS,ALHA
      DOUBLE PRECISION R,BB,AMO,AM,CR,DELTA,EO,ET,HRIS,HSS,
     &  PAPO,PHISO,PHRR,PHS,RHS1,RHS2,SIA,ALR,HS1,HS2,HSET
!
!-----------------------------------------------------------------------
!
! DELTA = SOLAR DECLINATION OF THE SUN;
! HSS = LOCAL HOUR ANGLE OF THE SUNSET, RADIANS;
! HSR = LOCAL HOUR ANGLE OF THE SUNRISE, RADIANS;
! ALMST = LOCAL MEAN SOLAR TIME IN HRS;
! ALST = STANDARD TIME OF THE TIME ZONE, IN HRS, COUNTED FROM MIDNIGHT, 0-24.0;
! ALSM = LONGITUDE OF THE STANDARD MERIDEAN, IN DEGREE; (*.PAR FILE)
! ALLM = LONGITUDE OF THE LOCAL MERIDEAN, IN DEGREES; (*.PAR FILE)
! ETA = -1, FOR WEST; + FOR EAST; (*.PAR FILE)
! MODELZ = ELEVATION ABOVE SEA LEVEL, M. (*.PAR FILE)
! ALPHSD = SUN EXIT ANGLE, 180 FOR HORIZONTAL; (*.PAR FILE)
! ALPHRD = SUN EMISION ANGLE, 0 DEGREE FOR HORIZONTAL; (*.PAR FILE)
! NM = NUMBER OF MONTH
! ND = DAY NUMBER IN THE DATE
!
!-----------------------------------------------------------------------
!
      PHCL = 0.D0
      PHRI = 0.D0
      PHPS = 0.D0
!
      PI  = 4.D0*ATAN(1.D0)

!     LOCAL GEOGRAPHIC LATITUDE, CONVERT TO RADIANS
      PHS = LAMBD0 * PI / 180.D0  ! LATITUDE
      ALPHS = ALPHSD * PI / 180.D0  ! EXIT ANGLE, RADIANS
      ALPHR = ALPHRD * PI / 180.D0  ! EMISSION ANGLE, RADIANS

!     COOPER 1969 SOLAR DECLINATION, IN RADIANS  (4.6)
      DELTA = 23.45D0*PI/180.D0*SIN(360.D0*(284.D0+DN)/365.D0*PI/180.D0)

!     DIFFERENCE BETWEEN TRUE SOLAR TIME AND MEAN SOLAR TIME
      ! (4.3)
      R = 2.D0 * PI * (DN - 1.D0) / 365.D0
!     DUFFIE AND BECKMAN 1959, ECCENTRICITY CORRECTION FACTION OF THE EARTH ORBIT
      ! (4.5)
      EO = 1.D0 + 0.033D0 * COS(2.D0 * PI / 365.D0 * DN)
!     EQUATION OF TIME, IN HRS  (4.2)
      ET = 3.8197D0 * (0.000075D0 + 0.001868D0 * COS(R)
     &  -0.032077D0*SIN(R)-0.014615D0*COS(2.D0*R)-0.04089D0*SIN(2.D0*R))

!     HOUR ANGLE AT SUNRISE, RADIANS  (4.9)
      HSS = ACOS( -TAN(PHS) * TAN(DELTA) )
      IF (HSS.LT.0.D0) THEN
        HSS=-HSS
      ENDIF
!     SUN SET, HRS  (4.11)
      HSET = 12.D0 + HSS * 12.D0 / PI - (PI - ALPHS) / PI * 12.D0
!     SUN RISE, HRS  (4.10)
      HRIS = 12.D0 - HSS * 12.D0 / PI + ALPHR / PI * 12.D0
!     CALCULATE HOUR ANGLE, TIME CORRECTION  (4.4)
      HS1 = T1 - ETADIR / 15.D0 * (ALSM - ALLM) + ET  ! HOURS
      RHS1 = (12.D0 - HS1) * PI / 12.D0   ! RADIANS
      HS2 = T2 - ETADIR / 15.D0 * (ALSM - ALLM) + ET  ! HOURS
      RHS2 = (12.D0 - HS2) * PI / 12.D0   ! RADIANS
!     RHS1/RHS2 IS # OF RADIANS OFF OF NOON, + BEFORE, - AFTER

!     NET SOLAR RADIATION, PHPS
      PHCL = 0.D0  ! CLEAR SKY SOLAR RADIATION
      PHRI = 0.D0  ! INCL. CLOUD EFFECTS, IF ANY
      PHPS = 0.D0  ! NET SOLAR, AFTER REFLECTION AT EARTH SURFACE

!     NO SUN, BEFORE SUNRISE OR AFTER SUNSET
      IF (HS1.GT.HSET.AND.HS2.GT.HSET) THEN
        RETURN
      ENDIF
      IF (HS1.LT.HRIS.AND.HS2.LT.HRIS) THEN
        RETURN
      ENDIF

      IF (HS1.LT.HRIS .AND. HS2.GT.HRIS) THEN
        RHS1=(12.D0-HRIS)*PI/12.D0
        HS1=HRIS
      ENDIF
      IF (HS2.GT.HSET.AND.HS1.LT.HSET) THEN
        RHS2=(12.0-HSET)*PI/12.D0
        HS2=HSET
      ENDIF

!     AVERAGE SOLAR TIME ANGLE
      ALHA = (RHS1 + RHS2) / 2.D0  ! RADIANS
!     TOTAL SOLAR RADIATION T1 TO T2, PER UNIT AREA, (4.13)-RADIANS, (4.14)-HOURS
      PHISO = 12.D0/PI*SIO*EO*((RHS1-RHS2)*SIN(DELTA)*SIN(PHS)+
     &        (SIN(RHS1)-SIN(RHS2))*COS(DELTA)*COS(PHS))

      SIA = SIN(DELTA) * SIN(PHS) + COS(DELTA) * COS(PHS) * COS(ALHA)
!     LINE ABOVE -- (4.7)
      ALPHA = ASIN( SIA ) * 180.D0 / PI  ! CONVERT TO DEGREES
      ! (4.17)
      AMO = 1.D0 / (SIA + 0.15D0 * (ALPHA + 3.885D0) ** (-1.253D0))
      ! (4.18)
      PAPO = EXP(-0.0001184D0 * MODELZ)
      ! (4.16)
      AM = AMO * PAPO
      ! (4.15)
      AM = 0.99D0 - 0.17D0 * AM
      ! ENERGY FLUX, REACHING GROUND UNDER CLEAR SKY
      PHCL = AM * PHISO

      IF (PHCL.LT.0.D0) PHCL=0.D0
      ! (4.19)
      PHRI = PHCL * ( 1.D0 - 0.0065D0 * CC **2 )
!     SOLAR RADIATION REACHING THE EARTH UNDER CLOUDY SKIES (ABOVE)

      IF (CICE.EQ.0) THEN  ! IF ALBE = 0, "OPEN WATER" CONDITIONS
        IF (PHCL.EQ.0.D0) THEN
          PHRR=0.D0
        ELSE  ! ESTIMATE REFLECTIVITY OF OPEN WATER SURFACE
          ! (4.25) - CLOUDINESS RATIO
          CR = MAX((1.D0 - PHRI / PHCL),0.D0)
          AA =  2.2D0 +CR**0.7D0/4.D0 -  (CR**0.7D0 - 0.4D0)**2 / 0.16D0
          BB = -1.02D0+CR**0.7D0/16.D0 + (CR**0.7D0 - 0.4D0)**2 / 0.64D0
          ! ESTIMATE OPEN WATER ALBEDO (4.22-4.24)
          ALR = AA * ALPHA ** BB
          ! AMOUNT OF SOLAR RADIATION REFLECTED
          PHRR = ALR * PHRI
        ENDIF

!     USE THE ALBEDO SPECIFIED TO INCLUDE REFLECTIVE EFFECTS OF ICE PRESENT
      ELSE
        ! (4.20)
        PHRR = ALBE * PHRI
        IF (PHCL.EQ.0.) PHRR=0.D0
      ENDIF
      ! NET SOLAR RADIATION BETWEEN T1-T2, (4.20)
      PHPS = PHRI - PHRR

      RETURN
      END SUBROUTINE SOLAR
!
!=======================================================================
!
!> @brief Computes the heat exchange coefficient with the ice cover
!!
!! @param[in]     H       PROPAGATION DEPTH
!! @param[in]     U       VELOCITY MAGNITUDE
!! @param[in]     TWAT    WATER TEMPERATURE
!! @param[in]     TFRZ    FREEZING POINT FOR WATER
!! @param[in]     ICETYPE ICE TYPE:
!!                        1 - OPEN WATER
!!                        2 - STATIC BORDER ICE, FULLY WITHIN THE BORDER ICE COVER
!!                        3 - STATIC BORDER ICE THAT HAS GROWN A SUFFICIENTLY THICK COVER
      DOUBLE PRECISION FUNCTION WATERICE_HEAT_COEF
     &(H,U,TWAT,TFRZ,ICETYPE)
!
      USE DECLARATIONS_KHIONE, ONLY: TC_WT,XNU,CWI1,CIW1,ATA
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, PARAMETER  :: EPS=1.D-2
      DOUBLE PRECISION, INTENT(IN) :: H,U,TWAT,TFRZ
      INTEGER, INTENT(IN)          :: ICETYPE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION RE, DH
!
!-----------------------------------------------------------------------
!
!     TODO: U SHOULD BE REPLACED BY |U_WATER - U_ICE|
!     REYNOLDS NUMBER
      DH = 4.D0*H
      RE = U * DH / XNU
!
!     DRY BANKS
      IF(DH.LE.EPS.AND.DH.GT.0.D0) THEN
        WATERICE_HEAT_COEF = 0.D0 !1394.D0
        RETURN
      ENDIF
!
!     LAMINAR FLOW
!     TODO: REMOVE ICETYPE CONDITION WHEN U IS
!           REPLACED BY |U_WATER - U_ICE|
      IF((RE.LT.2200.D0).OR.(ICETYPE.LE.1)) THEN
        WATERICE_HEAT_COEF = ATA*TC_WT/DH
!
      ELSE
!     TURBULENT FLOW
        IF( TWAT.GT.TFRZ ) THEN ! WATER TEMP.>TFRZ
          WATERICE_HEAT_COEF = CWI1*U**0.8D0/DH**0.2D0 ! CWI1 = 1448
        ELSE ! WATER TEMP.<TFRZ
          WATERICE_HEAT_COEF = CIW1*U**0.8D0/DH**0.2D0 ! CIW1 = 1118
        ENDIF
      ENDIF
!
      RETURN
!
!-----------------------------------------------------------------------
!
      END FUNCTION WATERICE_HEAT_COEF
!
!> @brief DETERMINES WHETHER IYEAR IS A LEAP YEAR
!!        DESCRIPTION - RETURNS 1 IF IYEAR IS A LEAP YEAR, 0 OTHERWISE
!!
!! @param[in]     IYEAR INDEX OF YEAR
      INTEGER FUNCTION LEAP
     &(IYEAR)
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: IYEAR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IF( MOD(IYEAR,4).EQ.0.AND.
     &   (MOD(IYEAR,100).NE.0.OR.MOD(IYEAR,400).EQ.0)) THEN
        LEAP = 1
      ELSE
        LEAP = 0
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END FUNCTION LEAP

!> @brief RETURNS DAY NUMBER OF THE YEAR (FRACTIONAL)
!!
!! @param[in]     IDAY   INDEX OF DAY
!! @param[in]     IHOUR  INDEX OF HOUR
!! @param[in]     IMIN   INDEX OF MINUTE
!! @param[in]     IMONTH INDEX OF MONTH
!! @param[in]     ISEC   INDEX OF SECOND
!! @param[in]     IYEAR  INDEX OF YEAR
      DOUBLE PRECISION FUNCTION DAYNUM
     &(IYEAR,IMONTH,IDAY,IHOUR,IMIN,ISEC)
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: IYEAR,IMONTH,IDAY,IHOUR,IMIN,ISEC
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!     INTEGER  LEAP
!     EXTERNAL LEAP
!
      INTEGER MONTH(12)
      PARAMETER ( MONTH=(/0,31,59,90,120,151,181,212,243,273,304,334/) )
!
!-----------------------------------------------------------------------
!
      DAYNUM = REAL(MONTH(IMONTH)+IDAY)
     &       + REAL(IHOUR)/24.D0+REAL(IMIN)/1440.D0+REAL(ISEC)/86400.D0
      IF(IMONTH.GT.2) DAYNUM = DAYNUM + REAL(LEAP(IYEAR))
!
!-----------------------------------------------------------------------
!
      RETURN
      END FUNCTION DAYNUM

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      END MODULE THERMAL_KHIONE
