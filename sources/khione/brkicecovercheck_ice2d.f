!                 *********************************
                  SUBROUTINE BRKICECOVERCHECK_ICE2D
!                 *********************************
     &(NRCH,TIME,WSERD,MAXBRK,NBKDTM,IBKCTR,BRKTIM,IREFNOD,
     & BRKDWSE,IBRKDTI,BRKWSE,NBKZON,NPOIN,H,ZF,ANFEM,
     & THIFEM,KNP,NPARELM,IDELTA,IRDIV,NELEM,IBKRCH,ICETYPEP,ICEORGP,
     & THIPS,THIPF,TISP,TIPP,ANP,UM,PMS,PMF,PM,THI0P,AREAP,EP)
!
!***********************************************************************
! TELEMAC2D   V8P0                                   19/12/2018
!***********************************************************************
!
!brief    MAIN COMPUTATION OF ICE PARTICLE DYNAMICS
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
      USE DECLARATIONS_KHIONE,ONLY: ANMAX,RHOICE,EF,ROI
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)    :: NRCH,MAXBRK,NELEM,IRDIV(NELEM),NPOIN
      INTEGER, INTENT(IN)    :: IBKCTR(MAXBRK,MAXBRK),IREFNOD(MAXBRK)
      INTEGER, INTENT(IN)    :: NBKDTM,IBRKDTI(MAXBRK),NBKZON(MAXBRK)
      INTEGER, INTENT(INOUT) :: IBKRCH(MAXBRK),KNP,ICETYPEP(KNP)
      INTEGER, INTENT(INOUT) :: ICEORGP(KNP),NPARELM(KNP),IDELTA(KNP)
      DOUBLE PRECISION, INTENT(IN) :: H(NPOIN),ZF(NPOIN),THIFEM(NPOIN)
      DOUBLE PRECISION, INTENT(IN) :: ANFEM(NELEM),TIME,BRKTIM(MAXBRK)
      DOUBLE PRECISION, INTENT(IN) :: BRKWSE(MAXBRK),BRKDWSE(MAXBRK)
      DOUBLE PRECISION, INTENT(INOUT) :: THI0P(KNP),THIPS(KNP)
      DOUBLE PRECISION, INTENT(INOUT) :: PMS(KNP),PMF(KNP),AREAP(KNP)
      DOUBLE PRECISION, INTENT(INOUT) :: TIPP(KNP),PM(KNP),THIPF(KNP)
      DOUBLE PRECISION, INTENT(INOUT) :: UM(KNP)
      DOUBLE PRECISION, INTENT(INOUT) :: ANP(KNP),EP(KNP),TISP(KNP)
      DOUBLE PRECISION, INTENT(INOUT) :: WSERD(MAXBRK,10*MAXBRK)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION :: SN1,SN2,RATIO,DTICE,DWSE,WSELV,WSEMIN
      LOGICAL ISELEMENTICECOVERD(NELEM),LOGBRK,USBRK
      INTEGER NIE,NCT,IRCH,JRCH,K,NREF,I,ITE,IBRKDS,J,
     & NELEMENTINREACH(MAXBRK),NICECOVEREDELEMENTINREACH(MAXBRK)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!      INITIALIZATION
       LOGBRK = .FALSE.
!
       DO NIE = 1, NELEM
         ISELEMENTICECOVERD(NIE) = .FALSE.
       ENDDO
       DO JRCH = 1, NRCH
         NELEMENTINREACH(JRCH) = 0
         NICECOVEREDELEMENTINREACH(JRCH) = 0
       ENDDO
       DO K = 1, KNP
         NIE = NPARELM(K)
         IF (NIE.GT.0.AND.IDELTA(K).EQ.2.AND.TISP(K).GT.0) THEN
           ISELEMENTICECOVERD(NIE) = .TRUE.
         ENDIF
       ENDDO
!
       DO NIE = 1, NELEM
         DO JRCH = 1, NRCH
           IF(IRDIV(NIE).EQ.JRCH) THEN
             NELEMENTINREACH(JRCH) = NELEMENTINREACH(JRCH) + 1
             IF(ISELEMENTICECOVERD(NIE)) THEN
               NCT = NICECOVEREDELEMENTINREACH(JRCH) + 1
               NICECOVEREDELEMENTINREACH(JRCH) = NCT
             ENDIF
           END IF
         ENDDO
       ENDDO
!
      DO JRCH = 1, NRCH
        SN1 = FLOAT(NELEMENTINREACH(JRCH))
        SN2 = FLOAT(NICECOVEREDELEMENTINREACH(JRCH))
        IF (SN1.GT.0.0) THEN
          RATIO = SN2 / SN1
          IF (RATIO.GT.0.01) THEN
             IBKRCH(JRCH) = 0
             ! THERE IS A ICE COVER AND NEED TO CALCULATE BREAKUP
          ELSE
            IBKRCH(JRCH) = -1
           !THERE IS NO ICE COVER, NO NEED TO CALCULATE BREAKUP
          END IF
        END IF
      ENDDO

!-------------------------------------------------------------
!
      DO 21 I = 1, NRCH
        NREF = IREFNOD(I)
        IF (NREF.GT.0) THEN
          DTICE = THIFEM(NREF) * ANFEM(NREF)
          CALL SAVEWSETIMESERIAL
     &   (I,NREF,WSELV,WSEMIN,WSERD,MAXBRK,NBKDTM,NPOIN,H,ZF,THIFEM,ROI)
          DWSE = WSELV - WSEMIN
          WRITE(*,*) 'REACH',I,WSELV,BRKWSE(I),IBKRCH(I)
          IF (IBKRCH(I).EQ.0) THEN
            WRITE(*,*) 'TIME',TIME,BRKTIM(I)
            IF (TIME.GT.BRKTIM(I)) THEN
              WRITE(*,*)'BREAK UP REACH BY BRKTIME',I,TIME,BRKTIM(I)
              IBKRCH(I) = 1
              LOGBRK = .TRUE.
             ELSEIF (WSELV.GE.BRKWSE(I)) THEN
               WRITE(*,*)'BREAK UP REACH BY BRKWSE',I
               WRITE(*,*)'WSELV=',WSELV,BRKWSE(I)
               IBKRCH(I) = 1
               LOGBRK = .TRUE.
             ELSEIF (DWSE.GE.BRKDWSE(I)) THEN
               WRITE(*,*)'BREAK UP REACH BY BRKDWSE',I
               IBKRCH(I) = 1
               LOGBRK = .TRUE.
             ELSEIF (IBRKDTI(I).EQ.1) THEN
               IF (DTICE.GT.0.AND.DWSE.GE.DTICE) THEN
               WRITE(*,*)'BREAK UP REACH BY DTICE',I
               IBKRCH(I) = 1
               LOGBRK = .TRUE.
             END IF
           END IF
         END IF
        END IF
 21   CONTINUE

!###> R.ATA, S.E.BOURBAN: THERE IS NO NEED TO CONNECT UPSTREAM
!     AND DOWNSTREAM JAMS (?)
!       IF(LOGBRK) THEN
!         USBRK = .TRUE.
!         ITE = 0
!         DO 51 WHILE (USBRK.AND.ITE.LE.NRCH)
!            ITE = ITE + 1
!            DO 41 IRCH = 1, NRCH
!               IF (IBKRCH(IRCH).EQ.0) THEN
!                  IBRKDS = 0
!                  IF (NBKZON(IRCH).GT.0) THEN
!                      DO 22 J = 1, NBKZON(IRCH)
!                        JRCH = IBKCTR(IRCH,J)
!                        IF (IBKRCH(JRCH).EQ.1) THEN
!                           IBRKDS = IBRKDS + 1
!                        END IF
! 22                   CONTINUE
!                 END IF
!                 IF (NBKZON(IRCH).EQ.IBRKDS.AND.IBRKDS.GT.0) THEN
!                      IBKRCH(IRCH) = 1
!         	            WRITE(*,*)'BREAKUP U/S REACH',IRCH
!                      USBRK = .TRUE.
!                 END IF
!               END IF
! 41         CONTINUE
! 51      CONTINUE
!###<
!       
        CALL COVERPAR2MOVINGPARCHECK
     &  (KNP,NPARELM,IDELTA,IRDIV,NELEM,IBKRCH,ICETYPEP,ICEORGP,
     &   THIPS,THIPF,TISP,TIPP,ANP,UM,PMS,PMF,PM,THI0P,MAXBRK,EP,AREAP)
!
!       ENDIF
      RETURN
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!
      END SUBROUTINE BRKICECOVERCHECK_ICE2D
