!             **********************************
              SUBROUTINE COVERPAR2MOVINGPARCHECK
!             **********************************
!
     & (KNP,NPARELM,IDELTA,IRDIV,NELEM,IBKRCH,ICETYPEP,ICEORGP,
     &  THIPS,THIPF,TISP,TIPP,ANP,UM,PMS,PMF,PM,THI0P,MAXBRK,EP,AREAP)
!
!***********************************************************************
! TELEMAC2D   V8P0                                   19/12/2018
!***********************************************************************
!
!brief   IF PARTICLE BECOMES FREE, INITIALIZE ITS CHARACTERISTICS
!
!history  FENGBIN.(UK) S. BOURBAN & R. ATA
!+        24/12/2018
!+        V8P0
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| AT             |-->|
!| WINDX,WINDY    |-->|
!| PLUIE          |-->|
!| MESH           |-->|
!| MAXFRO         |-->|
!| MARDAT,MARTIM  |-->|
!| NPOIN          |-->|
!| NELEM,NELMAX   |-->|
!| CHESTR         |-->|
!| U              |-->|
!| V              |-->|
!| H              |-->|
!| X,Y            |-->|
!| INDT          |-->| INDEX OF TEMPERATURE IN TRACER TABLE
!| T              |-->| TABLE OF ALL TRACERS (TEMPERATURE,FRAZIL,ETC.)
!| T1,T2,T3       |<->| WORKING ARRAYS
!| ZF             |-->| BATHYMTRY
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: KNP,NELEM,NPARELM(KNP),IBKRCH(MAXBRK)
      INTEGER, INTENT(IN) :: IRDIV(NELEM),MAXBRK
      INTEGER, INTENT(INOUT) :: ICETYPEP(KNP),ICEORGP(KNP),IDELTA(KNP)
      DOUBLE PRECISION,INTENT(INOUT) :: THIPS(KNP),THIPF(KNP),TISP(KNP)
      DOUBLE PRECISION,INTENT(INOUT) :: TIPP(KNP),ANP(KNP),UM(KNP)
      DOUBLE PRECISION,INTENT(INOUT) :: PMS(KNP),PMF(KNP),PM(KNP)
      DOUBLE PRECISION,INTENT(INOUT) :: THI0P(KNP),EP(KNP),AREAP(KNP)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
        INTEGER K,J,NIE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DO 10 K = 1, KNP
        NIE = NPARELM(K)
        IF (NIE.GT.0.AND.IDELTA(K).EQ.2) THEN
          DO J = 1, NRCH
            IF (IRDIV(NIE).EQ.J.AND.IBKRCH(J).EQ.1) THEN
              IDELTA(K) = 0
              ICETYPEP(K) = 0
!
             IF (ANMAX.GT.0) THEN
               THIPS(K) = (TISP(K)+(1.0-EP(K))*TIPP(K))/ANMAX
               THIPF(K) = 0.0
               TISP(K) = 0.0
               TIPP(K) = 0.0
               ANP(K) = ANMAX
               UM(K) = RHOICE*(THIPS(K)+(1.0-EF)*THIPF(K))*ANP(K)
               PMS(K) = UM(K) * AREAP(K)
               PMF(K) = 0.0
               PM(K) = PMS(K) + PMF(K)
               THI0P(K) = THIPS(K)
               ICEORGP(K) = 1
!
               GO TO 10
             ELSE
               WRITE(*,*) 'ANMAX IS LESS OR EQUAL TO ZERO.'
               STOP
             END IF
            END IF
          END DO
        END IF
 10   CONTINUE
!
        RETURN
        END SUBROUTINE COVERPAR2MOVINGPARCHECK

