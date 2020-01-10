!                    ************************
                     SUBROUTINE SOURCE_FRAZIL
!                    ************************
!
     &( NPOIN,TEXP,TN,HPROP,U,V,T1,S,MESH,
     &  DT,AT,MARDAT,MARTIM,LAMBD0 )
!
!***********************************************************************
! KHIONE   V7P2                                             02/11/2016
!***********************************************************************
!
!brief    COMPUTES CONTRIBUTION TO TRACER SOURCE TERMS RESULTING
!+        FROM FRAZIL ICE PROCESSES.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| NPOIN      |-->| NUMBER OF NODES IN THE MESH
!| IND_T      |-->| TRACER INDEX FOR WATER TEMPERATURE
!| DT         |-->| TIME STEP
!| AT         |-->| TIME IN SECONDS
!| NTRAC      |-->| NUMBER OF TRACERS
!| TEXP       |<--| EXPLICIT SOURCE TERM.
!| TN         |-->| TRACERS AT TIME N
!| HPROP      |-->| PROPAGATION DEPTH
!| LAMBD0     |-->| LATITUDE OF ORIGIN POINT (KEYWORD, IN DEGREES)
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_KHIONE, ONLY : THERMAL_BUDGET,ICOVER_IMPACT,
     &                CLOGGING,BD_ICE,
     &                IND_FRA,IND_T,IND_S,
     &                NC_FRA,ICETYPE,
     &                SUMPH,PHCL,PHRI,PHPS,PHIB,PHIE,PHIH,PHIP,
     &                ANFEM,THETA0,THETA1,BETA1,VBB,
     &                THIFEM,THIFEMS,THIFEMF,HUN,
     &                TMELT,SURF_EF,TCR,BCH,CP_EAU,RO0,
     &                RHO_ICE,LH_ICE
      USE METEO_KHIONE, ONLY : SYNC_METEO,
     &                         WINDX,WINDY,TAIR,TDEW,CLDC,VISBI,PLUIE
      USE THERMAL_KHIONE, ONLY : THERMAL_FLUXES,ICOVER_GROWTH,
     &                           FRAZIL_HEAT_COEF
      USE FREEZEUP_KHIONE, ONLY : THERMAL_GROWTH,MELTING_POINT,
     &                            EROSION_DEPOSITION
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)            :: NPOIN
      INTEGER, INTENT(IN)            :: MARDAT(3),MARTIM(3)
!
      DOUBLE PRECISION,INTENT(IN)    :: DT,AT
!
      TYPE(BIEF_OBJ), INTENT(IN)     :: TN
      TYPE(BIEF_OBJ), INTENT(INOUT)  :: TEXP
      TYPE(BIEF_OBJ), INTENT(INOUT)  :: T1,S
      TYPE(BIEF_MESH), INTENT(INOUT) :: MESH
      TYPE(BIEF_OBJ), INTENT(IN)     :: HPROP,U,V
      DOUBLE PRECISION, INTENT(IN)   :: LAMBD0
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER                     :: I,IT,J,K
      DOUBLE PRECISION, PARAMETER :: EPS=1.D-2
      DOUBLE PRECISION            :: CONSTSS
      DOUBLE PRECISION            :: VMAG,WMAG
      DOUBLE PRECISION            :: SRCT,SRCF,SRCF_CK
      DOUBLE PRECISION            :: SUM_FRZL,SUM_SRCF
      DOUBLE PRECISION            :: B2,B3,FHC,HIN
!
      INTRINSIC MAX
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!-----------------------------------------------------------------------
!
!=======================================================================
!
!     1 - FOR GOOD MEASURE - SHOULD BE DONE AT THE TELEMAC-2D LEVEL
!
!-----------------------------------------------------------------------
!
!     NOTE THAT "AT" FROM DIFSOU IS AREADY TOO FAR GONE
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
!     2 - THERMAL BALANCE, SUPERCOOLING AND FRAZIL GROWTH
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
          IF( HPROP%R(I).GT.EPS ) THEN
!
! ~~>       WIND SPEED EFFECTS ON ICE
            WMAG = SQRT( WINDX%R(I)**2 + WINDY%R(I)**2 )
! ~~>       FLOW SPEED EFFECTS ON ICE
            VMAG = SQRT( U%R(I)**2 + V%R(I)**2 )
!
!           ~~~~~~~~~~~~~~~~~~~~~~~
! ~~>       ATMOSPHERIC HEAT FLUXES
!           ~~~~~~~~~~~~~~~~~~~~~~~
            CALL THERMAL_FLUXES( TAIR%R(I),TN%ADR(IND_T)%P%R(I),
     &        TMELT%R(I), SRCT,
     &        TDEW%R(I),CLDC%R(I),VISBI%R(I),WMAG,PLUIE%R(I),
     &        SUMPH%R(I), PHCL%R(I),PHRI%R(I),
     &        PHPS%R(I),PHIB%R(I),PHIE%R(I),PHIH%R(I),PHIP%R(I),
     &        CONSTSS,ANFEM%R(I),DT,AT,HPROP%R(I),MARDAT,MARTIM,
     &        LAMBD0 )
!
! ~~>       SOURCE TERM FOR EXCHANGES BETWEEN AIR AND OPEN WATER
            IF( ICETYPE%I(I).LE.2 ) THEN
              TEXP%ADR(IND_T)%P%R(I) = TEXP%ADR(IND_T)%P%R(I) + SRCT
            ENDIF
!
!           ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
! ~~>       SUPER COOLING AND FRAZIL ICE GROWTH
!           ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            SRCF = 0.D0
            SUM_SRCF = 0.D0
            SUM_FRZL = 0.D0
!
! ~~>       LOOP ON ALL CLASS OF FRAZIL CRISTALS
            DO K=1,NC_FRA
              J = IND_FRA+K-1
!             COMPUTE THERMAL GROWTH OF FRAZIL CLASS K
              CALL THERMAL_GROWTH(
     &          TN%ADR(IND_T)%P%R(I),TN%ADR(J)%P%R(I),
     &          TN%ADR(MIN(J,IND_FRA+NC_FRA-1))%P%R(I),
     &          TMELT%R(I),DT,K,NC_FRA,SRCF,SRCF_CK)
!             SOURCE TERM FOR FRAZIL CONC. K
              TEXP%ADR(J)%P%R(I) = TEXP%ADR(J)%P%R(I) + SRCF_CK
!             SUMMING SRCF AND FRAZIL CONC.
              SUM_SRCF = SUM_SRCF + SRCF
              SUM_FRZL = SUM_FRZL + TN%ADR(J)%P%R(I)
            ENDDO
!
! ~~>       SOURCE TERM FOR TEMPERATURE (DUE TO FRAZIL GROWTH/DECAY)
            SRCT = SUM_SRCF*RHO_ICE*LH_ICE*CONSTSS/(1-SUM_FRZL)
     &        + SUM_SRCF*(TMELT%R(I)-TN%ADR(IND_T)%P%R(I))/(1-SUM_FRZL)
            TEXP%ADR(IND_T)%P%R(I) = TEXP%ADR(IND_T)%P%R(I) + SRCT
!
!           ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
! ~~>       BUOYANCY VELOCITY OF FRAZIL GRANULES
!           ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!           TODO
!           VBB%R(I) = ...
!
!           ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
! ~~>       FRAZIL ICE SINK/SOURCE TERM DUE TO MASS EXCHANGES
!           (DEPOSITION/EROSION) WITH ICE COVER
!           ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            DO J=IND_FRA,IND_FRA+NC_FRA-1
              CALL EROSION_DEPOSITION(
     &          TN%ADR(J)%P%R(I),SRCF,
     &          THETA0%R(I),THETA1%R(I),BETA1%R(I),
     &          VBB%R(I),THIFEMF%R(I),HUN%R(I),
     &          CONSTSS,ANFEM%R(I),VMAG,HPROP%R(I),.FALSE.)
!     &          ANFEM%R(I), VMAG,HPROP%R(I),(LIFCG%I(I).EQ.2))

! ~~>         SOURCE TERM FOR FRAZIL ICE
              TEXP%ADR(J)%P%R(I) = TEXP%ADR(J)%P%R(I) + SRCF
            ENDDO
!
!           ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
! ~~>       THERMAL EXPANSION/DECAY OF THE ICE COVER
!           ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            IF( ICETYPE%I(I).GT.2 ) THEN
              FHC = 0.D0
              IF( TN%ADR(IND_T)%P%R(I).GT.0.D0 ) THEN
                FHC = FRAZIL_HEAT_COEF(
     &            2*HPROP%R(I),VMAG,TN%ADR(IND_T)%P%R(I),TMELT%R(I) )
              ENDIF
!
!             COMPUTING ICE COVER THERMAL GROWTH
              CALL ICOVER_GROWTH( TAIR%R(I),TN%ADR(IND_T)%P%R(I),
     &          TMELT%R(I),SUMPH%R(I),
     &          ANFEM%R(I),THIFEMS%R(I),THIFEMF%R(I),
     &          SURF_EF,(0.D0), HIN,FHC, DT )
!
!             COMPUTING TOTAL ICE THICKNESS
              THIFEM%R(I) = THIFEMS%R(I) + THIFEMF%R(I) + HUN%R(I)
            ENDIF
!
! ~~>       COMPLETE MELT DOWN
            IF( (THIFEMS%R(I)+THIFEMF%R(I)).LE.0.D0 .AND.
     &           ANFEM%R(I).LE.0.D0 ) THEN
              IT = ICETYPE%I(I)
              IF( INT(IT/3)*3 .EQ. IT ) ICETYPE%I(I) = ICETYPE%I(I) / 3
              IF( INT(IT/5)*5 .EQ. IT ) ICETYPE%I(I) = ICETYPE%I(I) / 5
              IF( INT(IT/7)*7 .EQ. IT ) ICETYPE%I(I) = ICETYPE%I(I) / 7
            ENDIF
!
!           ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
! ~~>       THERMAL EXCHANGES BETWEEN WATER AND ICE COVER
!           ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
! ~~>       TODO: HEAT FLUXES BETWEEN WATER AND ICE
!!            IF( ANFEM%R(I).GT.0.5D0 ) THEN
!             CONSIDER ICE EFFECTS
!              DH = 2.D0*HPROP%R(I)
!            ELSE
!             DOES NOT CONSIDER ICE EFFECTS
!              DH = 4.D0*HPROP%R(I)
!            ENDIF
!            PHIW%R(I) = - ( TN%ADR(IND_T)%P%R(I)-TMELT%R(I) ) *
!     &        FRAZIL_HEAT_COEF( DH,VMAG,TN%ADR(IND_T)%P%R(I)-TMELT%R(I) )
!
!            TEXP%ADR(IND_T)%P%R(I) = TEXP%ADR(IND_T)%P%R(I) +
!     &        CONSTSS*PHIW%R(I)*ANFEM%R(I) / HPROP%R(I)
!
          ELSE
!
! ~~>       ATMOSPHERIC HEAT FLUXES
            PHCL%R(I) = 0.D0
            PHRI%R(I) = 0.D0
            PHPS%R(I) = 0.D0
            PHIB%R(I) = 0.D0
            PHIE%R(I) = 0.D0
            PHIH%R(I) = 0.D0
            PHIP%R(I) = 0.D0
!
            SUMPH%R(I) = 0.D0
!
          ENDIF
!
        ENDDO
!
      ENDIF
!
!=======================================================================
!
!     3 - ICE COVER
!
!-----------------------------------------------------------------------
!
!      IF( ICOVER_IMPACT ) THEN
!      ENDIF
!
!=======================================================================
!
!     5 - CLOGGING
!
!-----------------------------------------------------------------------
!
!      IF( CLOGGING ) THEN
!      ENDIF
!
!=======================================================================
!
!     7 - STATIC BORDER ICE GROWTH
!
!-----------------------------------------------------------------------
!
      IF( BD_ICE ) THEN
!
!-----------------------------------------------------------------------
!       PREPARATION TO STATIC BORDER ICE GROWTH
!
!       TODO: CAN BE REPLACED BY VOLU2DPAR
!
!       AREA AROUND NODES
        CALL VECTOR( T1,'=','MASBAS          ',U%ELM,1.D0,
     &                S,S,S,S,S,S,MESH,.FALSE.,S )
!       /!\ TODO: PARALELISATION
!
        B2 = BCH - 5.87D0 * LOG(BCH)
        DO I = 1,NPOIN
!
! ~~>     WIND SPEED EFFECTS ON ICE
          WMAG = SQRT( WINDX%R(I)**2 + WINDY%R(I)**2 )
! ~~>     FLOW SPEED EFFECTS ON ICE
          VMAG = SQRT( U%R(I)**2 + V%R(I)**2 )
!
! ~~> CRITICAL AIR TEMPERATURE FOR BORDER ICE GROWTH
          B3 = B2 + 5.87D0 * LOG( MAX( BCH, 2.D0*SQRT(T1%R(I)) ) )
          TCR%R(I) = TN%ADR(IND_T)%P%R(I) +
     &       SUMPH%R(I) / ( 1130.D0 * VMAG + B3 * WMAG )
          IF( ( TCR%R(I).LT.0.3D0*TAIR%R(I) ).AND.
     &        ( TAIR%R(I).LT.0.0D0 ) ) THEN
            TCR%R(I) = 0.3D0 * TAIR%R(I)
          ENDIF
          IF( SUMPH%R(I).GT.0.D0 ) TCR%R(I) = TAIR%R(I)
!         TODO: BUOYANT VELOCITY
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
