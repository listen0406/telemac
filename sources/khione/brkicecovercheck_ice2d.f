!                    *****************
             SUBROUTINE BRKICECOVERCHECK_ICE2D
!                    *****************
!

     &(NRCH,TIME,WSERD,MAXBRK,NBKDTM,IBKCTR,BRKTIM,IREFNOD,
     & BRKDWSE,IBRKDTI,BRKWSE,NBKZON,NPOIN,H,ZF,ANFEM,
     & THIFEM,
     & KNP,NPARELM,IDELTA,IRDIV,NELEM,IBKRCH,ICETYPEP,ICEORGP,
     & THIPS,THIPF,TISP,TIPP,ANP,UM,PMS,PMF,PM,THI0P,AREAP,EP)

      USE DECLARATIONS_KHIONE,ONLY: ANMAX,RHOICE,EF,ROI
      IMPLICIT NONE
      INTEGER, INTENT(IN) :: NRCH,MAXBRK,NELEM,IRDIV(NELEM),NPOIN,
     &                       IBKCTR(MAXBRK,MAXBRK),IREFNOD(MAXBRK),
     &                       NBKDTM,IBRKDTI(MAXBRK),NBKZON(MAXBRK)
      INTEGER, INTENT(INOUT) :: IBKRCH(MAXBRK),KNP,ICETYPEP(KNP),
     &                           ICEORGP(KNP),NPARELM(KNP),
     &                            IDELTA(KNP)
      DOUBLE PRECISION, INTENT(IN) :: H(NPOIN),ZF(NPOIN),THIFEM(NPOIN),
     &                                ANFEM(NELEM),TIME,BRKTIM(MAXBRK),
     &                                BRKWSE(MAXBRK),BRKDWSE(MAXBRK)
!      DOUBLE PRECISION, INTENT(IN) :: COVTI(MAXBRK)
      DOUBLE PRECISION, INTENT(INOUT) ::
     & UM(KNP),ANP(KNP),THI0P(KNP),THIPS(KNP),THIPF(KNP),
     & PMS(KNP),PMF(KNP),AREAP(KNP),EP(KNP),TISP(KNP),
     & TIPP(KNP),PM(KNP),WSERD(MAXBRK,10*MAXBRK)

!      INTEGER,INTENT(OUT) :: IBRZON(MAXBRK)
      DOUBLE PRECISION :: SN1,SN2,RATIO,DTICE,DWSE,WSELV,WSEMIN
      LOGICAL ISELEMENTICECOVERD(NELEM),LOGBRK,USBRK
      INTEGER NIE,NCT,IRCH,JRCH,K,NREF,I,ITE,IBRKDS,J,
     & NELEMENTINREACH(MAXBRK),NICECOVEREDELEMENTINREACH(MAXBRK)

       LOGBRK = .FALSE.

       DO 10 NIE = 1, NELEM
          ISELEMENTICECOVERD(NIE) = .FALSE.
  10   CONTINUE

       DO 20 JRCH = 1, NRCH
          NELEMENTINREACH(JRCH) = 0
          NICECOVEREDELEMENTINREACH(JRCH) = 0
  20   CONTINUE

       DO 30 K = 1, KNP
               NIE = NPARELM(K)
          IF (NIE.GT.0.AND.IDELTA(K).EQ.2.AND.TISP(K).GT.0) THEN
             ISELEMENTICECOVERD(NIE) = .TRUE.
          END IF
  30   CONTINUE

       DO 50 NIE = 1, NELEM
          DO 40 JRCH = 1, NRCH
             IF (IRDIV(NIE).EQ.JRCH) THEN
                NELEMENTINREACH(JRCH) = NELEMENTINREACH(JRCH) + 1
                   IF (ISELEMENTICECOVERD(NIE)) THEN
                      NCT = NICECOVEREDELEMENTINREACH(JRCH) + 1
                      NICECOVEREDELEMENTINREACH(JRCH) = NCT
                        END IF
                   END IF
 40       CONTINUE
 50   CONTINUE

      DO 60 JRCH = 1, NRCH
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
 60   CONTINUE

!-------------------------------------------------------------

      DO 21 I = 1, NRCH
          NREF = IREFNOD(I)
          IF (NREF.GT.0) THEN
            DTICE = THIFEM(NREF) * ANFEM(NREF)
            CALL SAVEWSETIMESERIAL
     &   (I,NREF,WSELV,WSEMIN,WSERD,MAXBRK,NBKDTM,NPOIN,H,ZF,THIFEM,ROI)
            DWSE = WSELV - WSEMIN
!C	      WRITE(*,*)I,WSELV,DWSE,BRKDWSE(I)
!          IF(I.EQ.4) THEN
            WRITE(*,*) 'REACH',I,WSELV,BRKWSE(I),IBKRCH(I)
!          ENDIF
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

         CALL COVERPAR2MOVINGPARCHECK
     &          (KNP,NPARELM,IDELTA,IRDIV,NELEM,IBKRCH,ICETYPEP,ICEORGP,
     &           THIPS,THIPF,TISP,TIPP,ANP,UM,PMS,PMF,PM,THI0P,MAXBRK)

       ENDIF

      RETURN

!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      CONTAINS
!
!-----------------------------------------------------------------------
!
        SUBROUTINE SAVEWSETIMESERIAL
     &  (IRCH,NREF,WSELV,WSEMIN,WSERD,MAXBRK,NBKDTM,NPOIN,H,ZF,
     &    THIFEM,ROI)
        INTEGER, INTENT(IN) :: IRCH,NREF,NPOIN,NBKDTM,MAXBRK
        DOUBLE PRECISION,INTENT(IN) :: H(NPOIN),ZF(NPOIN),THIFEM(NPOIN),
     &                                 ROI
        DOUBLE PRECISION,INTENT(OUT) :: WSELV,WSEMIN,
     &                                  WSERD(MAXBRK,10*MAXBRK)
        INTEGER K,J
        DOUBLE PRECISION :: WSER,HW,HMIN

        WSEMIN = 1.0E5
        HMIN = 1.0E-4
        K = 0

        DO 10 J = 1, NBKDTM
            WSER = WSERD(IRCH,J)
            IF (WSER.GT.0.0) THEN
              K = K + 1
              IF (WSER.LT.WSEMIN) WSEMIN = WSER
            END IF
 10     CONTINUE

!       WATER SURFACE ELEVATION
        HW = AMAX1(H(NREF),HMIN)
        WSELV = HW + ZF(NREF) + ROI*THIFEM(NREF)
        IF (K.EQ.0) THEN
            WSERD(IRCH,1) = WSELV
            WSEMIN = WSELV
        ELSEIF (K.LT.NBKDTM) THEN
            WSERD(IRCH,K+1) = WSELV
        ELSE
          DO 15 J = 1, NBKDTM - 1
              WSERD(IRCH,J) = WSERD(IRCH,J+1)
15        CONTINUE
          WSERD(IRCH,NBKDTM) = WSELV
        END IF


        RETURN
        END SUBROUTINE SAVEWSETIMESERIAL


!
!-----------------------------------------------------------------------
!
        SUBROUTINE COVERPAR2MOVINGPARCHECK
     &          (KNP,NPARELM,IDELTA,IRDIV,NELEM,IBKRCH,ICETYPEP,ICEORGP,
     &           THIPS,THIPF,TISP,TIPP,ANP,UM,PMS,PMF,PM,THI0P,MAXBRK)
        INTEGER, INTENT(IN) :: KNP,NELEM,NPARELM(KNP),IBKRCH(MAXBRK),
     &                         IRDIV(NELEM),MAXBRK
        INTEGER, INTENT(INOUT) :: ICETYPEP(KNP),ICEORGP(KNP),IDELTA(KNP)
        DOUBLE PRECISION,INTENT(OUT) :: THIPS(KNP),THIPF(KNP),TISP(KNP),
     &                                  TIPP(KNP),ANP(KNP),UM(KNP),
     &                                  PMS(KNP),PMF(KNP),PM(KNP),
     &                                  THI0P(KNP)
        INTEGER K,J,NIE

      DO 10 K = 1, KNP
         NIE = NPARELM(K)
         IF (NIE.GT.0.AND.IDELTA(K).EQ.2) THEN
          DO J = 1, NRCH
            IF (IRDIV(NIE).EQ.J.AND.IBKRCH(J).EQ.1) THEN
	            IDELTA(K) = 0
	            ICETYPEP(K) = 0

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

	               GO TO 10
	            ELSE
	               WRITE(*,*) 'ANMAX IS LESS OR EQUAL TO ZERO.'
	               STOP
	            END IF
            END IF
          END DO
	       END IF
 10   CONTINUE


        RETURN
        END SUBROUTINE COVERPAR2MOVINGPARCHECK
!--------------------------------------------------------------------------

      END SUBROUTINE BRKICECOVERCHECK_ICE2D
