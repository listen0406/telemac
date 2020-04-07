!                    ********************
                     SUBROUTINE INIT_TRAC
!                    ********************
!
     &(T,TN,HN,HTN,NS,NTRAC,NSEG,NPTFR,SMTR,FLUXT,
     & FLUHTEMP,FLUHBTEMP,MASSOU,FLUTENT,FLUTSOR,
     & SMH,NREJET,ISCE,TSCE2,MAXSCE,MAXTRA,
     & NREG,TNP,PT_IN_POLY,TBOR,U,V,FLBOR)
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!>@brief    INITIALISES TRACERS.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param  [in,out]  FLUXT         FLUX FOR TRACER AT TIME N
!>@param  [in,out]  FLUHBTEMP     BORD FLUX FOR TRACER
!>@param  [in,out]  FLUHTEMP      FLUX FOR TRACER
!>@param  [in]      HN            WATER DEPTH AT TIME N
!>@param  [in,out]  HTN           TRACER*DEPTH AT TIME N
!>@param  [in]      NPTFR         NUMBER OF BOUNDARY POINTS
!>@param  [in]      NS            TOTAL NUMER OF POINTS IN THE MESH
!>@param  [in]      NSEG          NUMBER OF EDGES IN THE MESH
!>@param  [in]      NTRAC         NUMBER OF TRACERS
!>@param  [in]      ISCE          GLOBAL INDICES OF SOURCE POINTS
!>@param  [in]      MAXSCE        MAXIMUM NUMBER OF SOURCES
!>@param  [in]      MAXTRA        MAXIMUM NUMER OF TRACERS
!>@param  [in]      NREG          NUMBER OF SOURCE REGIONS
!>@param  [in]      NREJET        NUMBER OF SOURCE/SINK
!>@param  [in]      PT_IN_POLY    NUMBERS OF NODES CONTAINED IN THE
!                                 SOURCE REGIONS
!>@param  [in]      SMH           SOURCE TERMS FOR CONTINUITY EQUATION
!>@param  [in,out]  SMTR          SOURCE TERMS FOR TRACEUR
!>@param  [in]      TNP           NUMBER OF MESH POINTS CONTAINED IN
!                                 SOURCE REGIONS
!>@param  [in]      TSCE2         VALUES OF TRACERS AT SOURCES
!>@param  [in,out]  T             TRACER
!>@param  [in]      TBOR          BC FOR T
!>@param  [in]      TN            TRACER AT TIME N
!>@param  [in]      U             X-VELOCITY COMPONENTS AT TIME N
!>@param  [in]      V             Y-VELOCITY COMPONENTS AT TIME N
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_GAIA, ONLY: FLUER_ADV,FLUDPT_ADV,NSUSP_TEL
      USE DECLARATIONS_TELEMAC2D, ONLY: IND_SED,LITBOR
      USE DECLARATIONS_TELEMAC, ONLY: COUPLING,KENT
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER         , INTENT(IN)    :: NS,NSEG,NPTFR,NTRAC
      INTEGER         , INTENT(IN)    :: NREJET,ISCE(*)
      INTEGER         , INTENT(IN)    :: MAXSCE,MAXTRA
      INTEGER         , INTENT(IN)    :: NREG
      INTEGER         , INTENT(IN)    :: TNP(NREG)
      INTEGER         , INTENT(IN)    :: PT_IN_POLY(MAXSCE,*)
      DOUBLE PRECISION, INTENT(IN)    :: TSCE2(MAXSCE,MAXTRA)
      DOUBLE PRECISION, INTENT(INOUT) :: MASSOU(*),U(NS),V(NS)
      DOUBLE PRECISION, INTENT(INOUT) :: FLUTENT(*),FLUTSOR(*)
      DOUBLE PRECISION, INTENT(IN)    :: SMH(NS)
      DOUBLE PRECISION, INTENT(IN)    :: HN(NS)
      TYPE(BIEF_OBJ), INTENT(IN)      :: TN,TBOR
      TYPE(BIEF_OBJ), INTENT(INOUT)   :: T,HTN
      TYPE(BIEF_OBJ), INTENT(INOUT)   :: SMTR,FLUXT,FLUHTEMP,FLUHBTEMP
      TYPE(BIEF_OBJ) , INTENT(INOUT)  :: FLBOR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IS,I,II,TTL,IREG,NSG,ITRAC,ISUSP
!
      DO ITRAC=1,NTRAC
!
!       INIT GLOBAL BALANCE
        MASSOU(ITRAC) = 0.D0
        FLUTENT(ITRAC)= 0.D0
        FLUTSOR(ITRAC)= 0.D0
!
        DO IS=1,NS
!         INIT CONSERVATIVE VAR FOR TRACER
          HTN%ADR(ITRAC)%P%R(IS)=HN(IS)*TN%ADR(ITRAC)%P%R(IS)
!         INIT SOURCE TERM FOR TRACER
          SMTR%ADR(ITRAC)%P%R(IS)=0.D0
        ENDDO
!
!       INIT SOURCE TERM FOR TRACER
        IF(NREJET.NE.0.AND.NREG.EQ.0) THEN
          DO I=1,NREJET
            IS =ISCE(I)
            IF(IS.GT.0) THEN
              SMTR%ADR(ITRAC)%P%R(IS)=SMH(IS)*TSCE2(I,ITRAC)
            ENDIF
          ENDDO
        ELSEIF(NREJET.NE.0.AND.NREG.NE.0) THEN
          DO IREG=1,NREG
            TTL=TNP(IREG)
!           TEST USEFUL FOR PARALLEL MODE
            IF(TTL.NE.0) THEN
              DO I=1,TTL
                II=PT_IN_POLY(IREG,I)
                SMTR%ADR(ITRAC)%P%R(II)=SMH(II)*TSCE2(IREG,ITRAC)
              ENDDO
            ENDIF
          ENDDO
        ENDIF
!
        IF(INCLUS(COUPLING,'GAIA').AND.
     &    (ITRAC.GE.IND_SED.AND.ITRAC.LT.IND_SED+NSUSP_TEL)) THEN
          ISUSP=ITRAC-IND_SED+1
          CALL PREP_ADVECTION_GAIA(U,V,0,1,
     &         ISUSP,LITBOR%ADR(ITRAC)%P%I,TBOR%ADR(ITRAC)%P%R,
     &         TN%ADR(ITRAC)%P%R,KENT,FLBOR,HN)
          MASSOU(ITRAC)=0.D0
          DO IS=1,NS
            SMTR%ADR(ITRAC)%P%R(IS)=FLUER_ADV%R(I)-FLUDPT_ADV%R(I)
          ENDDO
        ENDIF
!
!       INIT FLUXES
        DO NSG=1,NSEG
          FLUXT%ADR(ITRAC)%P%R(NSG)=0.D0
          FLUHTEMP%ADR(ITRAC)%P%R(NSG)=0.D0
        ENDDO
!
!       INIT BOUNDARY FLUXES
        DO IS=1,NPTFR
          FLUHBTEMP%ADR(ITRAC)%P%R(IS)=0.D0
        ENDDO
!
        CALL OS('X=Y     ',X=T%ADR(ITRAC)%P,Y=TN%ADR(ITRAC)%P)
!
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
