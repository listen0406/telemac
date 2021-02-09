!                   *************************
                    SUBROUTINE SOURCE_THERMAL
!                   *************************
!
     &( NPOIN,TEXP,TIMP,TN,HN,U,V,T1,S,MESH,
     &  DT,AT,MARDAT,MARTIM,LAMBD0,CF,AK,EP,ITURB_TEL,GRAV )
!
!***********************************************************************
! KHIONE   V7P2                                             02/11/2016
!***********************************************************************
!
!brief    COMPUTES CONTRIBUTION TO TRACER SOURCE TERMS RESULTING
!+        FROM FRAZIL ICE PROCESSES.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| AK         |-->| TURBULENT KINETIC ENERGY K AT TIME T(N+1)
!| AT         |-->| TIME IN SECONDS
!| DT         |-->| TIME STEP
!| EP         |-->| TURBULENT ENERGY DISSIPATION AT TIME T(N+1)
!| GRAV       |-->| GRAVITY CONSTANT
!| HN         |-->| WATER DEPTH AT TIME N
!| IND_T      |-->| TRACER INDEX FOR WATER TEMPERATURE
!| ITURB_TEL  |-->| T2D TURBULENCE MODEL
!| LAMBD0     |-->| LATITUDE OF ORIGIN POINT (KEYWORD, IN DEGREES)
!| MARDAT     |-->| DATE (YEAR,MONTH,DAY)
!| MARTIM     |-->| TIME (HOUR,MINUTE,SECOND)
!| MESH       |<->| MESH STRUCTURE
!| NPOIN      |-->| NUMBER OF NODES IN THE MESH
!| NTRAC      |-->| NUMBER OF TRACERS
!| S          |<->| VOID STRUCTURE
!| T1         |<->| WORKING ARRAY
!| TEXP       |<--| EXPLICIT SOURCE TERM.
!| TIMP       |<--| IMPLICIT SOURCE TERM.
!| TN         |-->| TRACERS AT TIME N
!| U          |-->| X COMPONENT OF THE VELOCITY
!| V          |-->| Y COMPONENT OF THE VELOCITY
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_KHIONE, ONLY : THERMAL_BUDGET,BD_ICE,
     &                IND_FRA,IND_T,IND_S,NC_FRA,ICETYPE,ICELOC,
     &                ICETYPEP,SUMPH,SUMPH_ICE,PHCL,PHRI,PHPS,PHIB,PHIE,
     &                PHIH,PHIP,PHIW,ANFEM,THIFEM,THIFEMS,TMELT,TCR,BCH,
     &                CP_EAU,RO0,RHO_ICE,LH_ICE,ITGM,KGM,EPSGM,ALPGM,
     &                NUTGM,SALINITY,INRJB,IND_DCI,IND_DTI,
     &                PRE_MIN,DYN_ICOVER
      USE METEO_TELEMAC, ONLY : SYNC_METEO,RAINFALL,
     &                          WINDX,WINDY,TAIR,TDEW,CLDC,VISBI
      USE THERMAL_KHIONE, ONLY : THERMAL_FLUXES,ICOVER_GROWTH,
     &                           WATERICE_HEAT_COEF
      USE FREEZEUP_KHIONE, ONLY : THERMAL_GROWTH,MELTING_POINT,
     &  SEEDING,SECONDARY_NUCLEATION,FLOCCULATION_BREAKUP,
     &  TURBULENT_PARAMETERS,EROSION_DEPOSITION
      USE INTERFACE_KHIONE, EX_SOURCE_FRAZIL => SOURCE_FRAZIL
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)            :: NPOIN,ITURB_TEL
      INTEGER, INTENT(IN)            :: MARDAT(3),MARTIM(3)
!
      DOUBLE PRECISION,INTENT(IN)    :: DT,AT,GRAV
!
      TYPE(BIEF_OBJ), INTENT(IN)     :: AK,EP
      TYPE(BIEF_OBJ), INTENT(INOUT)  :: TN
      TYPE(BIEF_OBJ), INTENT(INOUT)  :: TEXP,TIMP
      TYPE(BIEF_OBJ), INTENT(INOUT)  :: T1,S
      TYPE(BIEF_MESH),INTENT(INOUT)  :: MESH
      TYPE(BIEF_OBJ), INTENT(IN)     :: HN,U,V,CF
      DOUBLE PRECISION, INTENT(IN)   :: LAMBD0
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      LOGICAL                     :: LIMFLAG,MINFLAG
      INTEGER                     :: I,IT,J,IL,ITP,K
      DOUBLE PRECISION, PARAMETER :: EPS=1.D-2
      DOUBLE PRECISION            :: CONSTSS
      DOUBLE PRECISION            :: VMAG,WMAG
      DOUBLE PRECISION            :: SRCT,SRCSR
      DOUBLE PRECISION            :: SRCGM_EXP(NC_FRA)
      DOUBLE PRECISION            :: SRCGM_IMP(NC_FRA)
      DOUBLE PRECISION            :: SRCSE(NC_FRA)
      DOUBLE PRECISION            :: SRCSN(NC_FRA)
      DOUBLE PRECISION            :: SRCFB(NC_FRA)
      DOUBLE PRECISION            :: SRCP(NC_FRA)
      DOUBLE PRECISION            :: SRCTI
      DOUBLE PRECISION            :: SUM_FRZL,SUM_SRCGM,SUM_SRCP
      DOUBLE PRECISION            :: B2,B3,HWI,HIN
!
      INTRINSIC MAX
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!-----------------------------------------------------------------------
!
!=======================================================================
!
!     FOR GOOD MEASURE - SHOULD BE DONE AT THE TELEMAC-2D LEVEL
!
!-----------------------------------------------------------------------
!
!     NOTE THAT "AT" FROM DIFSOU IS AREADY TOO FAR GONE
      HIN = 0.D0
      CALL SYNC_METEO(AT-DT)
!
!=======================================================================
!
!     MELTING POINT
!
!-----------------------------------------------------------------------
!
      IF( IND_S.NE.0 ) THEN
        DO I = 1,NPOIN
          TMELT%R(I) = MELTING_POINT( TN%ADR(IND_S)%P%R(I) )
        ENDDO
      ENDIF
!
!=======================================================================
!
!     THERMAL BALANCE, SUPERCOOLING AND FRAZIL GROWTH
!
!-----------------------------------------------------------------------
!
      IF( THERMAL_BUDGET ) THEN
!
!       MAJORATED RADIATION
        CONSTSS = 1.D0/(RO0*CP_EAU)
!
        DO I = 1,NPOIN
!
! ~~>     DOES NOT APPLY HEAT EXCHANGES ON DRY BANKS
          IF( HN%R(I).GT.EPS ) THEN
!
! ~~>       WIND SPEED
            WMAG = SQRT( WINDX%R(I)**2 + WINDY%R(I)**2 )
! ~~>       FLOW SPEED
            VMAG = SQRT( U%R(I)**2 + V%R(I)**2 )
!
!           ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
! ~~>       COMPUTING TOTAL ICE COVER THICKNESS AND SURFACE FRACTION
!           ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            IF(DYN_ICOVER) THEN
!             TOTAL ti = STATIC ICE ti + DYN. ICE ti
              THIFEM%R(I) = THIFEMS%R(I) + TN%ADR(IND_DTI)%P%R(I)
!             TOTAL Ci = MAX(STATIC ICE Ci, DYN. ICE Ci)
              ANFEM%R(I) = MAX(ANFEM%R(I), TN%ADR(IND_DCI)%P%R(I))
            ELSE
              THIFEM%R(I) = THIFEMS%R(I)
            ENDIF
!
!           ~~~~~~~~~~~~~~~~~~~~~~~
! ~~>       ATMOSPHERIC HEAT FLUXES
!           ~~~~~~~~~~~~~~~~~~~~~~~
!           COMPUTATION OF HEAT FLUXES BETWEEN ATMO AND ICE COVER
            IF(ANFEM%R(I).GT. 0.D0) THEN
              CALL THERMAL_FLUXES(TAIR%R(I),TN%ADR(IND_T)%P%R(I),
     &          TMELT%R(I),TDEW%R(I),CLDC%R(I),VISBI%R(I),WMAG,
     &          RAINFALL%R(I),SUMPH_ICE%R(I),PHCL%R(I),PHRI%R(I),
     &          PHPS%R(I),PHIB%R(I),PHIE%R(I),PHIH%R(I),PHIP%R(I),
     &          ANFEM%R(I),DT,AT,MARDAT,MARTIM,LAMBD0,1)
            ELSE
              SUMPH_ICE%R(I) = 0.D0
            ENDIF
!
!           COMPUTATION OF HEAT FLUXES BETWEEN ATMO AND OPEN WATER
            CALL THERMAL_FLUXES(TAIR%R(I),TN%ADR(IND_T)%P%R(I),
     &        TMELT%R(I),TDEW%R(I),CLDC%R(I),VISBI%R(I),WMAG,
     &        RAINFALL%R(I),SUMPH%R(I),PHCL%R(I),PHRI%R(I),PHPS%R(I),
     &        PHIB%R(I),PHIE%R(I),PHIH%R(I),PHIP%R(I),ANFEM%R(I),
     &        DT,AT,MARDAT,MARTIM,LAMBD0,0)
!
!           ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
! ~~>       HEAT FLUX BETWEEN WATER AND ICE COVER
!           ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            HWI = WATERICE_HEAT_COEF(
     &        HN%R(I),VMAG,TN%ADR(IND_T)%P%R(I),TMELT%R(I) )
            PHIW%R(I) = - HWI*(TN%ADR(IND_T)%P%R(I) - TMELT%R(I))
!
!           ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
! ~~>       SOURCE TERM FOR EXCHANGES AT THE SURFACE
!           (HEAT EXCHANGES WITH THE ATMOSPHERE AND ICE COVER)
!           ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            SRCT = CONSTSS*( SUMPH%R(I)*(1.D0-ANFEM%R(I))
     &           + PHIW%R(I)*ANFEM%R(I) )/ HN%R(I)
            TEXP%ADR(IND_T)%P%R(I) = TEXP%ADR(IND_T)%P%R(I) + SRCT
!
          ENDIF
!
        ENDDO
!
      ENDIF
!
!
!=======================================================================
!
!     STATIC BORDER ICE GROWTH
!
!-----------------------------------------------------------------------
!
      IF( BD_ICE ) THEN
!
!-----------------------------------------------------------------------
!       PREPARATION TO STATIC BORDER ICE GROWTH
!
!       AREA AROUND NODES
!       TODO: CAN BE REPLACED BY VOLU2DPAR
        CALL VECTOR( T1,'=','MASBAS          ',U%ELM,1.D0,
     &                S,S,S,S,S,S,MESH,.FALSE.,S )
!       /!\ TODO: PARALELISATION
!
        B2 = BCH - 5.87D0 * LOG(BCH)
!
        DO I = 1,NPOIN
! ~~>     WIND SPEED EFFECTS ON ICE
          WMAG = SQRT( WINDX%R(I)**2 + WINDY%R(I)**2 )
!
! ~~>     FLOW SPEED EFFECTS ON ICE
          VMAG = SQRT( U%R(I)**2 + V%R(I)**2 )
!
! ~~>     CRITICAL AIR TEMPERATURE FOR BORDER ICE GROWTH
          B3 = B2 + 5.87D0 * LOG( MAX( BCH, 2.D0*SQRT(T1%R(I)) ) )
          TCR%R(I) = TN%ADR(IND_T)%P%R(I) +
     &       SUMPH%R(I) / ( 1130.D0 * VMAG + B3 * WMAG )
          IF( ( TCR%R(I).LT.0.3D0*TAIR%R(I) ).AND.
     &        ( TAIR%R(I).LT.0.0D0 ) ) THEN
            TCR%R(I) = 0.3D0 * TAIR%R(I)
          ENDIF
          IF( SUMPH%R(I).GT.0.D0 ) TCR%R(I) = TAIR%R(I)
!
        ENDDO
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
!
!-----------------------------------------------------------------------
!
      END
