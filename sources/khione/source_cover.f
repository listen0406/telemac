!                   ***********************
                    SUBROUTINE SOURCE_COVER
!                   ***********************
!
     &(NPOIN,TEXP,TN,HN,DT)
!
!***********************************************************************
! KHIONE   V7P2                                             02/11/2016
!***********************************************************************
!
!brief    COMPUTES CONTRIBUTION TO TRACER SOURCE TERMS RESULTING
!+        FROM FRAZIL ICE PROCESSES.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| AT         |-->| TIME IN SECONDS
!| DT         |-->| TIME STEP
!| HN         |-->| WATER DEPTH AT TIME N
!| IND_T      |-->| TRACER INDEX FOR WATER TEMPERATURE
!| LAMBD0     |-->| LATITUDE OF ORIGIN POINT (KEYWORD, IN DEGREES)
!| MARDAT     |-->| DATE (YEAR,MONTH,DAY)
!| MARTIM     |-->| TIME (HOUR,MINUTE,SECOND)
!| NPOIN      |-->| NUMBER OF NODES IN THE MESH
!| NTRAC      |-->| NUMBER OF TRACERS
!| TEXP       |<--| EXPLICIT SOURCE TERM.
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_KHIONE, ONLY : THERMAL_BUDGET,IND_T,ICETYPE,
     &                ICELOC,ICETYPEP,SUMPH_ICE,ANFEM,THIFEM,THIFEMS,
     &                TMELT,IND_DCI,IND_DTI,PRE_MIN,DYN_ICOVER,HWI,
     &                SUM_SRCP
      USE METEO_TELEMAC, ONLY : SYNC_METEO
      USE THERMAL_KHIONE, ONLY : THERMAL_FLUXES,ICOVER_GROWTH,
     &                           WATERICE_HEAT_COEF
      USE FREEZEUP_KHIONE, ONLY : THERMAL_GROWTH,MELTING_POINT,
     &  SEEDING,SECONDARY_NUCLEATION,FLOCCULATION_BREAKUP,
     &  TURBULENT_PARAMETERS,EROSION_DEPOSITION
      USE INTERFACE_KHIONE, EX_SOURCE_COVER => SOURCE_COVER
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)            :: NPOIN
!
      DOUBLE PRECISION,INTENT(IN)    :: DT
!
      TYPE(BIEF_OBJ), INTENT(INOUT)  :: TN
      TYPE(BIEF_OBJ), INTENT(INOUT)  :: TEXP
      TYPE(BIEF_OBJ), INTENT(IN)     :: HN
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER                     :: I,IT,IL,ITP
      DOUBLE PRECISION, PARAMETER :: EPS=1.D-2
      DOUBLE PRECISION            :: SRCTI_M,SRCCI_M
      DOUBLE PRECISION            :: SRCTI_P,SRCCI_P
      DOUBLE PRECISION            :: CIDIFF,TIDIFF
!
      INTRINSIC MAX
!
!=======================================================================
!
!     DYNAMIC AND STATIC ICE COVER EVOLUTION
!
!-----------------------------------------------------------------------
!
      IF( THERMAL_BUDGET ) THEN
!
        DO I = 1,NPOIN
!
! ~~>     DOES NOT APPLY HEAT EXCHANGES ON DRY BANKS
          IF( HN%R(I).GT.EPS ) THEN
!
!           ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
! ~~>       MASS EXCHANGES BETWEEN SUSPENDED FRAZIL ICE AND
!           THE ICE COVER I.E. DEPOSITION AND EROSION
!           ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            IF(DYN_ICOVER) THEN
!             SURFACE FRACTION LOWER THAN MAXIMUM
!             > SOURCE ON SURFACE FRACTION / CONSTANT THICKNESS
              IF(TN%ADR(IND_DCI)%P%R(I).LT.1.D0) THEN
!
!               IF SOURCE GIVES GREATER SURFACE FRACTION THAN 1
!               > SPLIT SOURCE AND UPDATE BOTH FRACTION AND THICKNESS
                IF(TN%ADR(IND_DCI)%P%R(I) -
     &             DT*SUM_SRCP%R(I)/PRE_MIN.GT.1.D0) THEN
                  CIDIFF = 1.D0 - TN%ADR(IND_DCI)%P%R(I)
                  SRCTI_M = PRE_MIN*(-SUM_SRCP%R(I)/PRE_MIN - CIDIFF/DT)
                  SRCCI_M = CIDIFF/DT
!               IF SOURCE GIVES SURFACE FRACTION LOWER THAN 1
!               > UPDATE OF SURFACE FRACTION AT MINIMAL THICKNESS
                ELSE
                  SRCTI_M = MAX(PRE_MIN-TN%ADR(IND_DTI)%P%R(I),
     &                          0.D0)/DT
                  SRCCI_M = -SUM_SRCP%R(I)/PRE_MIN
                ENDIF
!
!             SURFACE FRACTION AT MAXIMUM
!             > SOURCE ON SURFACE THICKNESS
              ELSE
!               IF SOURCE GIVES LOWER THICKNESS THAN PRE_MIN
!               > SPLIT SOURCE AND UPDATE BOTH FRACTION AND THICKNESS
                IF(TN%ADR(IND_DTI)%P%R(I) -
     &             DT*SUM_SRCP%R(I).LT.PRE_MIN) THEN
                  TIDIFF = PRE_MIN - TN%ADR(IND_DTI)%P%R(I)
                  SRCTI_M = TIDIFF/DT
                  SRCCI_M = (-SUM_SRCP%R(I) - TIDIFF/DT)/PRE_MIN
!               IF SOURCE GIVES GREATER THICKNESS THAN PRE_MIN
!               > UPDATE OF THICKNESS AT MAXIMAL SURFACE FRACTION
                ELSE
                  SRCTI_M = -SUM_SRCP%R(I)
                  SRCCI_M = 0.D0
                ENDIF
!
              ENDIF

            ENDIF
!
!           ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
! ~~>       THERMAL EXPANSION/DECAY OF THE ICE COVER
!           ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            IF(ANFEM%R(I).GT.0.D0) THEN
              CALL ICOVER_GROWTH( SRCTI_P,TN%ADR(IND_T)%P%R(I),
     &          TMELT%R(I),SUMPH_ICE%R(I),THIFEM%R(I),HWI%R(I),DT)
!
!             THERMAL EXPANSION/DECAY OF DYNAMIC ICE LAYER
              IF((DYN_ICOVER).AND.(THIFEMS%R(I).LE.0.D0)) THEN
                SRCCI_P = 0.D0
                IF(SRCTI_P.LE.(-1.D0*TN%ADR(IND_DTI)%P%R(I))) THEN
!                 COMPLETE MELTDOWN OF DYNAMIC ICE COVER
                  SRCTI_P = -TN%ADR(IND_DTI)%P%R(I)/DT
                ENDIF
!
!             THERMAL EXPANSION/DECAY OF STATIC ICE LAYER
              ELSE
                IF(ICETYPE%I(I).GT.1) THEN
                  IF( SRCTI_P.LE.(-1.D0*THIFEMS%R(I)) ) THEN
!                   COMPLETE MELTDOWN OF STATIC ICE COVER
                    THIFEMS%R(I) = 0.D0
                  ELSE
!                   STANDARD THERMAL EXPANSION OR MELTING
                    THIFEMS%R(I) = THIFEMS%R(I) + SRCTI_P*DT
                  ENDIF
                ENDIF
              ENDIF

            ELSE
              SRCCI_P = 0.D0
              SRCTI_P = 0.D0
            ENDIF
!
!           COMPLETE MELT DOWN OF BORDER ICE
            IF( THIFEMS%R(I).LE.0.D0 .AND.
     &          ANFEM%R(I).LE.0.D0 ) THEN
              IT = ICETYPE%I(I)
              ITP = ICETYPEP%I(I)
              IL = ICELOC%I(I)
              IF( IT.EQ.2 ) ICETYPE%I(I) = 1
              IF( IL.EQ.3 ) ICELOC%I(I) = 1
              IF( ITP.EQ.2 ) ICETYPEP%I(I) = 1
            ENDIF
!
!
! ~~>       EXPLICIT SOURCE TERM FOR THE ICE COVER
!           **************************************
            IF(DYN_ICOVER) THEN
!             SOURCE FOR ICE COVER FRACTION
              TEXP%ADR(IND_DCI)%P%R(I) = TEXP%ADR(IND_DCI)%P%R(I)
     &                                 + SRCCI_M + SRCCI_P
!             SOURCE FOR ICE COVER THICKNESS
              TEXP%ADR(IND_DTI)%P%R(I) = TEXP%ADR(IND_DTI)%P%R(I)
     &                                 + SRCTI_M + SRCTI_P
            ENDIF
!
          ENDIF
        ENDDO
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
!
!-----------------------------------------------------------------------
!
      END
