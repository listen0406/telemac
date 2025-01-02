!> @brief GIVES THE VARIABLE NAMES FOR THE RESULTS AND GEOMETRY
!!        FILES (TEXTE).
!!
!! @param[in,out] TEXTE  NAMES OF VARIABLES
!! @param[in,out] MNEMO  ALIASES FOR THE VARIABLES IN THE STEERING FILE
!! @param[in]     MAXVAR MAXIMUM NUMBER OF OUTPUT VARIABLES
      SUBROUTINE NOMVAR_TOMAWAC
     &(TEXTE,MNEMO,MAXVAR)
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_TOMAWAC, EX_NOMVAR_TOMAWAC => NOMVAR_TOMAWAC
      IMPLICIT NONE
!
      INTEGER, INTENT(IN)         ::      MAXVAR
      CHARACTER(LEN=32), INTENT(INOUT) :: TEXTE(MAXVAR)
      CHARACTER(LEN=8) , INTENT(INOUT) :: MNEMO(MAXVAR)
!-----------------------------------------------------------------------
!
!     ENGLISH
!
      IF (LNG.EQ.LNG_EN) THEN
!
        TEXTE (1 ) = 'VARIANCE M0     M2              '
        TEXTE (2 ) = 'WAVE HEIGHT HM0 M               '
        TEXTE (3 ) = 'MEAN DIRECTION  DEG             '
        TEXTE (4 ) = 'WAVE SPREAD     DEG             '
        TEXTE (5 ) = 'BOTTOM          M               '
        TEXTE (6 ) = 'WATER DEPTH     M               '
        TEXTE (7 ) = 'VELOCITY U      M/S             '
        TEXTE (8 ) = 'VELOCITY V      M/S             '
        TEXTE (9 ) = 'WIND ALONG X    M/S             '
        TEXTE (10) = 'WIND ALONG Y    M/S             '
        TEXTE (11) = 'FORCE FX        M/S2            '
        TEXTE (12) = 'FORCE FY        M/S2            '
        TEXTE (13) = 'STRESS SXX      M3/S2           '
        TEXTE (14) = 'STRESS SXY      M3/S2           '
        TEXTE (15) = 'STRESS SYY      M3/S2           '
        TEXTE (16) = 'BOTTOM VELOCITY M/S             '
        TEXTE (17) = 'PRIVATE 1       UNIT   ??       '
        TEXTE (18) = 'MEAN FREQ FMOY  HZ              '
        TEXTE (19) = 'MEAN FREQ FM01  HZ              '
        TEXTE (20) = 'MEAN FREQ FM02  HZ              '
        TEXTE (21) = 'PEAK FREQ FPD   HZ              '
        TEXTE (22) = 'PEAK FREQ FPR5  HZ              '
        TEXTE (23) = 'PEAK FREQ FPR8  HZ              '
        TEXTE (24) = 'USTAR           M/S             '
        TEXTE (25) = 'CD                              '
        TEXTE (26) = 'Z0              M               '
        TEXTE (27) = 'WAVE STRESS     KG/(M.S2)       '
        TEXTE (28) = 'MEAN PERIOD TMOYS               '
        TEXTE (29) = 'MEAN PERIOD TM01S               '
        TEXTE (30) = 'MEAN PERIOD TM02S               '
        TEXTE (31) = 'PEAK PERIOD TPD S               '
        TEXTE (32) = 'PEAK PERIOD TPR5S               '
        TEXTE (33) = 'PEAK PERIOD TPR8S               '
        TEXTE (34) = 'WAVE POWER      KW/M            '
        TEXTE (35) = 'BREAKING RAT    1/S             '
        TEXTE (36) = 'WHITE CAPING    1/S             '
        TEXTE (37) = 'SURFACE ROLLER EM3/S2           '
        TEXTE (38) = 'BREAKER DISSIP  M2/S            '
        TEXTE (39) = 'ROLLER DISSIP   M3/S3           '
        TEXTE (40) = 'PEAK DIRECTION  DEG             '
        TEXTE (41) = 'WAVE HEIGHT 1   M               '
        TEXTE (42) = 'WAVE HEIGHT 2   M               '
        TEXTE (43) = 'WAVE HEIGHT 3   M               '
        TEXTE (44) = 'WAVE HEIGHT 4   M               '
        TEXTE (45) = 'WAVE HEIGHT 5   M               '
        TEXTE (46) = 'PERIOD TP 1     S               '
        TEXTE (47) = 'PERIOD TP 2     S               '
        TEXTE (48) = 'PERIOD TP 3     S               '
        TEXTE (49) = 'PERIOD TP 4     S               '
        TEXTE (50) = 'PERIOD TP 5     S               '
!-----------------------------------------------------------------------
!
!  FRENCH OR OTHER
!
      ELSE
!
        TEXTE (1 ) = 'VARIANCE M0     M2              '
        TEXTE (2 ) = 'HAUTEUR HM0     M               '
        TEXTE (3 ) = 'DIRECTION MOY   DEG             '
        TEXTE (4 ) = 'ETALEMENT DIREC DEG             '
        TEXTE (5 ) = 'FOND            M               '
        TEXTE (6 ) = 'HAUTEUR D''EAU   M               '
        TEXTE (7 ) = 'VITESSE U       M/S             '
        TEXTE (8 ) = 'VITESSE V       M/S             '
        TEXTE (9 ) = 'VENT X          M/S             '
        TEXTE (10) = 'VENT Y          M/S             '
        TEXTE (11) = 'FORCE FX        M/S2            '
        TEXTE (12) = 'FORCE FY        M/S2            '
        TEXTE (13) = 'CONTRAINTE SXX  M3/S2           '
        TEXTE (14) = 'CONTRAINTE SXY  M3/S2           '
        TEXTE (15) = 'CONTRAINTE SYY  M3/S2           '
        TEXTE (16) = 'VITESSE FOND    M/S             '
        TEXTE (17) = 'PRIVE 1         UNIT   ??       '
        TEXTE (18) = 'FREQ MOY FMOY   HZ              '
        TEXTE (19) = 'FREQ MOY FM01   HZ              '
        TEXTE (20) = 'FREQ MOY FM02   HZ              '
        TEXTE (21) = 'FREQ PIC FPD    HZ              '
        TEXTE (22) = 'FREQ PIC FPR5   HZ              '
        TEXTE (23) = 'FREQ PIC FPR8   HZ              '
        TEXTE (24) = 'USTAR           M/S             '
        TEXTE (25) = 'CD                              '
        TEXTE (26) = 'Z0              M               '
        TEXTE (27) = 'CONTRAINTE SURF KG/(M.S2)       '
        TEXTE (28) = 'PERIODE MOY TMOYS               '
        TEXTE (29) = 'PERIODE MOY TM01S               '
        TEXTE (30) = 'PERIODE MOY TM02S               '
        TEXTE (31) = 'PERIODE PIC TPD S               '
        TEXTE (32) = 'PERIODE PIC TPR5S               '
        TEXTE (33) = 'PERIODE PIC TPR8S               '
        TEXTE (34) = 'PUISSANCE HOULE KW/M            '
        TEXTE (35) = 'TAUX DEFERLEMENT                '
        TEXTE (36) = 'TAUX MOUTONEMENT                '
        TEXTE (37) = 'ENERGIE ROULEAU M3/S2           '
        TEXTE (38) = 'DISSIP DEFERL   M2/S            '
        TEXTE (39) = 'DISSIP ROULEAU  M3/S3           '
        TEXTE (40) = 'DIRECTION PIC   DEG             '
        TEXTE (41) = 'HAUTEUR HM0 1   M               '
        TEXTE (42) = 'HAUTEUR HM0 2   M               '
        TEXTE (43) = 'HAUTEUR HM0 3   M               '
        TEXTE (44) = 'HAUTEUR HM0 4   M               '
        TEXTE (45) = 'HAUTEUR HM0 5   M               '
        TEXTE (46) = 'PERIODE TP 1    S               '
        TEXTE (47) = 'PERIODE TP 2    S               '
        TEXTE (48) = 'PERIODE TP 3    S               '
        TEXTE (49) = 'PERIODE TP 4    S               '
        TEXTE (50) = 'PERIODE TP 5    S               '
      ENDIF
!-----------------------------------------------------------------------
!
!   ALIASES FOR THE VARIABLES IN THE STEERING FILE
!
      MNEMO(1)    = 'M0      '
      MNEMO(2)    = 'HM0     '
      MNEMO(3)    = 'DMOY    '
      MNEMO(4)    = 'SPD     '
      MNEMO(5)    = 'ZF      '
      MNEMO(6)    = 'WD      '
      MNEMO(7)    = 'UX      '
      MNEMO(8)    = 'UY      '
      MNEMO(9)    = 'VX      '
      MNEMO(10)   = 'VY      '
      MNEMO(11)   = 'FX      '
      MNEMO(12)   = 'FY      '
      MNEMO(13)   = 'SXX     '
      MNEMO(14)   = 'SXY     '
      MNEMO(15)   = 'SYY     '
      MNEMO(16)   = 'UWB     '
      MNEMO(17)   = 'PRI     '
      MNEMO(18)   = 'FMOY    '
      MNEMO(19)   = 'FM01    '
      MNEMO(20)   = 'FM02    '
      MNEMO(21)   = 'FPD     '
      MNEMO(22)   = 'FPR5    '
      MNEMO(23)   = 'FPR8    '
      MNEMO(24)   = 'US      '
      MNEMO(25)   = 'CD      '
      MNEMO(26)   = 'Z0      '
      MNEMO(27)   = 'WS      '
      MNEMO(28)   = 'TMOY    '
      MNEMO(29)   = 'TM01    '
      MNEMO(30)   = 'TM02    '
      MNEMO(31)   = 'TPD     '
      MNEMO(32)   = 'TPR5    '
      MNEMO(33)   = 'TPR8    '
      MNEMO(34)   = 'POW     '
      MNEMO(35)   = 'BETA    '
      MNEMO(36)   = 'BETAWC  '
      MNEMO(37)   = 'SRE     '
      MNEMO(38)   = 'DBR     '
      MNEMO(39)   = 'DSR     '
      MNEMO(40)   = 'DPIC    '
      MNEMO(41)   = 'HM0_SYS '
      MNEMO(42)   = 'HM0_SYS '
      MNEMO(43)   = 'HM0_SYS '
      MNEMO(44)   = 'HM0_SYS '
      MNEMO(45)   = 'HM0_SYS '
      MNEMO(46)   = 'TP_SYS  '
      MNEMO(47)   = 'TP_SYS  '
      MNEMO(48)   = 'TP_SYS  '
      MNEMO(49)   = 'TP_SYS  '
      MNEMO(50)   = 'TP_SYS  '

!
!-----------------------------------------------------------------------
!
      RETURN
      END
