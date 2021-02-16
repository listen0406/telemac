!                   ************************
                    SUBROUTINE SOURCE_FRAZIL
!                   ************************
!
     &(NPOIN,TEXP,TIMP,TN,HN,U,V,DT,CF,AK,EP,ITURB_TEL )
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
!| HN         |-->| WATER DEPTH AT TIME N
!| IND_T      |-->| TRACER INDEX FOR WATER TEMPERATURE
!| ITURB_TEL  |-->| T2D TURBULENCE MODEL
!| LAMBD0     |-->| LATITUDE OF ORIGIN POINT (KEYWORD, IN DEGREES)
!| MARDAT     |-->| DATE (YEAR,MONTH,DAY)
!| MARTIM     |-->| TIME (HOUR,MINUTE,SECOND)
!| NPOIN      |-->| NUMBER OF NODES IN THE MESH
!| NTRAC      |-->| NUMBER OF TRACERS
!| TEXP       |<--| EXPLICIT SOURCE TERM.
!| TIMP       |<--| IMPLICIT SOURCE TERM.
!| U          |-->| X COMPONENT OF THE VELOCITY
!| V          |-->| Y COMPONENT OF THE VELOCITY
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_KHIONE, ONLY : THERMAL_BUDGET,IND_FRA,IND_T,
     &                IND_S,NC_FRA,ANFEM,THIFEM,THIFEMS,TMELT,CP_EAU,
     &                RO0,RHO_ICE,LH_ICE,ITGM,KGM,EPSGM,ALPGM,NUTGM,
     &                SALINITY,INRJB,DYN_ICOVER,SUM_SRCP,IND_DTI
      USE METEO_TELEMAC, ONLY : SYNC_METEO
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
!
      DOUBLE PRECISION,INTENT(IN)    :: DT
!
      TYPE(BIEF_OBJ), INTENT(IN)     :: AK,EP
      TYPE(BIEF_OBJ), INTENT(INOUT)  :: TN
      TYPE(BIEF_OBJ), INTENT(INOUT)  :: TEXP,TIMP
      TYPE(BIEF_OBJ), INTENT(IN)     :: HN,U,V,CF
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      LOGICAL                     :: LIMFLAG,MINFLAG
      INTEGER                     :: I,J,K
      DOUBLE PRECISION, PARAMETER :: EPS=1.D-2
      DOUBLE PRECISION            :: CONSTSS
      DOUBLE PRECISION            :: VMAG
      DOUBLE PRECISION            :: SRCT,SRCSR
      DOUBLE PRECISION            :: SRCGM_EXP(NC_FRA)
      DOUBLE PRECISION            :: SRCGM_IMP(NC_FRA)
      DOUBLE PRECISION            :: SRCSE(NC_FRA)
      DOUBLE PRECISION            :: SRCSN(NC_FRA)
      DOUBLE PRECISION            :: SRCFB(NC_FRA)
      DOUBLE PRECISION            :: SRCP(NC_FRA)
      DOUBLE PRECISION            :: SUM_FRZL,SUM_SRCGM
      DOUBLE PRECISION            :: HIN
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
!           ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
! ~~>       COMPUTING TOTAL ICE COVER THICKNESS
!           ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            IF(DYN_ICOVER) THEN
!             TOTAL ti = STATIC ICE ti + DYN. ICE ti
              THIFEM%R(I) = THIFEMS%R(I) + TN%ADR(IND_DTI)%P%R(I)
            ELSE
              THIFEM%R(I) = THIFEMS%R(I)
            ENDIF
!
! ~~>       FLOW SPEED
            VMAG = SQRT( U%R(I)**2 + V%R(I)**2 )
!
!           ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
! ~~>       SUPER COOLING AND FRAZIL ICE EVOLUTION
!           ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
! ~~>       TURBULENT PARAMETERS
            CALL TURBULENT_PARAMETERS(I,VMAG,HN%R(I),
     &        KGM%R(I),EPSGM%R(I),ALPGM%R(I),NUTGM%R(I),
     &        CF%R(I),AK,EP,ITURB_TEL)
!
! ~~>       SEEDING
            CALL SEEDING(I,TN,TMELT%R(I),SRCSE,MINFLAG)
!
! ~~>       COMPUTE THERMAL GROWTH/DECAY
            CALL THERMAL_GROWTH(I,TN,TMELT%R(I),DT,
     &        SRCGM_EXP,SRCGM_IMP,SUM_SRCGM,SUM_FRZL,
     &        EPSGM%R(I),ALPGM%R(I),NUTGM%R(I),CONSTSS,
     &        LIMFLAG)

! ~~>       COMPUTE SECONDARY NUCLEATION AND FLOCCULATION
            CALL SECONDARY_NUCLEATION(I,TN,DT,SRCSN,
     &        EPSGM%R(I),LIMFLAG,MINFLAG)
!
! ~~>       COMPUTE FLOCCULATION AND BREAKUP
            CALL FLOCCULATION_BREAKUP(I,TN,DT,SRCFB,
     &        LIMFLAG,MINFLAG)
!
! ~~>       EXCHANGE WITH ICE COVER (EROSION/DEPOSITION)
            CALL EROSION_DEPOSITION(I,TN,DT,SRCP,SUM_SRCP%R(I),
     &        HN%R(I),ANFEM%R(I),THIFEM%R(I),LIMFLAG,MINFLAG)
!
! ~~>       EXPLICIT/IMPLICIT SOURCE TERM FOR FRAZIL CONC. K
!           ************************************************
            DO K=1,NC_FRA
              J = IND_FRA+K-1
              IF(ITGM.EQ.1) THEN
                TEXP%ADR(J)%P%R(I) = TEXP%ADR(J)%P%R(I)
     &                             + SRCGM_EXP(K) + SRCSE(K)
     &                             + SRCSN(K) + SRCFB(K)
     &                             + SRCP(K)
              ELSE IF(ITGM.EQ.2) THEN
                TEXP%ADR(J)%P%R(I) = TEXP%ADR(J)%P%R(I)
     &                             + SRCGM_EXP(K) + SRCSE(K)
     &                             + SRCSN(K) + SRCFB(K)
     &                             + SRCP(K)
                TIMP%ADR(J)%P%R(I) = TIMP%ADR(J)%P%R(I)
     &                             + SRCGM_IMP(K)*HN%R(I)
              ENDIF
!
!             POSITIVITY WARNING
              IF(TEXP%ADR(J)%P%R(I).LT.(-TN%ADR(J)%P%R(I)/DT))THEN
                WRITE(LU,*) ''
                WRITE(LU,*) 'POSITIVITY OF FRAZIL CONC. '
                WRITE(LU,*) 'MAY BE COMPROMISED '
                WRITE(LU,*) ''
                WRITE(LU,*) 'CHECK TIME STEP '
                WRITE(LU,*) 'OR CHECK MODEL PARAMETERS '
                WRITE(LU,*) ''
                CALL PLANTE(1)
                STOP
              ENDIF
            ENDDO
!
! ~~>       EXPLICIT/IMPLICIT SOURCE TERM FOR TEMPERATURE
!           *********************************************
            IF (INRJB.EQ.1) THEN
              SRCT = SUM_SRCGM*RHO_ICE*LH_ICE*CONSTSS
            ELSE IF(INRJB.EQ.2) THEN
              SRCT = SUM_SRCGM*RHO_ICE*LH_ICE*CONSTSS/(1.D0-SUM_FRZL)
     &             + SUM_SRCGM*RHO_ICE*(TN%ADR(IND_T)%P%R(I)-TMELT%R(I))
     &               /(RO0*(1.D0-SUM_FRZL))
            ENDIF
!
            IF(ITGM.EQ.1) THEN
              TEXP%ADR(IND_T)%P%R(I) = TEXP%ADR(IND_T)%P%R(I) + SRCT
            ELSE IF(ITGM.EQ.2) THEN
              TEXP%ADR(IND_T)%P%R(I) = TEXP%ADR(IND_T)%P%R(I)
     &                               + SRCT*TMELT%R(I)
              TIMP%ADR(IND_T)%P%R(I) = TIMP%ADR(IND_T)%P%R(I)
     &                               - SRCT*HN%R(I)
            ENDIF
!
! ~~>       EXPLICIT SOURCE TERM FOR SALINITY (SALT REJECTION)
!           **************************************************
            IF (SALINITY) THEN
              SRCSR = RHO_ICE*TN%ADR(IND_S)%P%R(I)*SUM_SRCGM/RO0
              TEXP%ADR(IND_S)%P%R(I) = TEXP%ADR(IND_S)%P%R(I) + SRCSR
            ENDIF
!
          ENDIF !HN.GT.EPS
!
        ENDDO !NPOIN LOOP
!
      ENDIF !THERMAL_BUDGET
!
!-----------------------------------------------------------------------
!
      RETURN
!
!-----------------------------------------------------------------------
!
      END
