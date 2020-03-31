!                    ********************
                     SUBROUTINE INIT_TRAC
!                    ********************
!
     &(T,TN,HN,HTN,NS,NTRAC,NSEG,NPTFR,SMTR,FLUXT,
     & FLUHTEMP,FLUHBTEMP,MASSOU,FLUTENT,FLUTSOR,
     & SMH,NREJET,ISCE,TSCE2,MAXSCE,MAXTRA,DIMT,
     & NREG,TNP,PT_IN_POLY)
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!>@brief    INITIALISES TRACERS.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param  [in,out]  FLUHBTEMP    BORD FLUX FOR TRACER
!>@param  [in,out]  FLUHTEMP      FLUX FOR TRACER
!| NPTFR          |-->| NUMBER OF BOUNDARY POINTS
!| NS             |-->| TOTAL NUMER OF POINTS IN THE MESH
!| NSEG           |-->| NUMBER OF EDGES IN THE MESH
!| NTRAC          |-->| NUMBER OF TRACERS
!| SMH            |-->| SOURCE TERMS FOR CONTINUITY EQUATION
!| SMTR           |<--| TRACER SOURCE TERMS
!| ISCE           |-->| GLOBAL INDICES OF SOURCE POINTS
!| MAXSCE         |-->| MAXIMUM NUMBER OF SOURCES
!| MAXTRA         |-->| MAXIMUM NUMER OF TRACERS
!| DIMT           |-->| DIMENSION OF THE TRACER
!| NREG           |-->| NUMBER OF SOURCE REGIONS
!| NREJET         |-->| NUMBER OF SOURCE/SINK
!| PT_IN_POLY     |-->| NUMBERS OF NODES CONTAINED IN THE SOURCE REGIONS
!| SMH            |-->| SOURCE TERMS FOR CONTINUITY EQUATION
!| TNP            |-->| NUMBER OF MESH POINTS CONTAINED IN SOURCE REGIONS
!| TSCE2          |-->| VALUES OF TRACERS AT SOURCES
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER         , INTENT(IN)    :: NS,NSEG,NPTFR,NTRAC
      INTEGER         , INTENT(IN)    :: NREJET,ISCE(*),DIMT
      INTEGER         , INTENT(IN)    :: MAXSCE,MAXTRA
      INTEGER         , INTENT(IN)    :: NREG
      INTEGER         , INTENT(IN)    :: TNP(NREG)
      INTEGER         , INTENT(IN)    :: PT_IN_POLY(MAXSCE,*)
      DOUBLE PRECISION, INTENT(IN)    :: TSCE2(MAXSCE,MAXTRA)
      DOUBLE PRECISION, INTENT(INOUT) :: MASSOU(*)
      DOUBLE PRECISION, INTENT(INOUT) :: FLUTENT(*),FLUTSOR(*)
      DOUBLE PRECISION, INTENT(IN)    :: SMH(NS)
      DOUBLE PRECISION, INTENT(IN)    :: HN(NS)
      TYPE(BIEF_OBJ), INTENT(IN)      :: TN
      TYPE(BIEF_OBJ), INTENT(INOUT)   :: T,HTN
      TYPE(BIEF_OBJ), INTENT(INOUT)   :: SMTR,FLUXT,FLUHTEMP,FLUHBTEMP
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IS,I,II,TTL,IREG,NSG,ITRAC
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
