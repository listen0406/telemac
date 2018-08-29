!                    **************************
                     SUBROUTINE BORDERICE_ICE2D
!                    **************************
!
     &(NPOIN,U,V,TCR,VZ,VB,WS,ANFEM,TW,TINTVL,WINDX,WINDY,
     & CHESTR,LINKED,MAXLNK,MAXNOD,NELEM,NODE1,NODE2,NODE3,ISBANK,
     & DWB,ISBORDER,ICEREGION,KNP,XP0,XP,UPX,UPY,NPARELM,THIFEM,THIFEMF,
     & THIFEMS,JAMFEM,XFEM,YFEM,SUMPHW)
!
!***********************************************************************
! KHIONE   V8P0                                   21/08/2018
!***********************************************************************
!
!brief    DEFINES BORDER ICE
!+
!
!history  S.E. BOURBAN (HRW) R. ATA (LNHE)
!+        19/08/2018
!+        V8P0
!+   
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!|             |-->| 
!|             |-->|
!|             |-->| 
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_WAQTEL, ONLY : TAIR
      USE DECLARATIONS_ICE2D , ONLY : RHOAIR,RHOW,HWA,ANMAXBORDER,
     &                                HI0,HWA,VCRBOM,XLATEN,TC,VCRBOR
      IMPLICIT NONE
!
!-----------------------------------------------------------------------
!
      INTEGER,INTENT(IN)    :: NPOIN,MAXLNK,MAXNOD,LINKED(MAXLNK,MAXNOD)
      INTEGER,INTENT(IN)             :: NELEM,NODE1(NELEM),NODE2(NELEM)
      INTEGER,INTENT(IN)             :: NODE3(NELEM),KNP,NPARELM(KNP)
      INTEGER,INTENT(INOUT)          :: ISBORDER(NPOIN),ICEREGION(NPOIN)
      INTEGER,INTENT(INOUT)          :: ISBANK(NPOIN),JAMFEM(NPOIN)
      DOUBLE PRECISION,INTENT(IN)    :: U(NPOIN),V(NPOIN)
      DOUBLE PRECISION,INTENT(IN)    :: TINTVL,WINDX(NPOIN),WINDY(NPOIN)
      DOUBLE PRECISION,INTENT(IN)    :: CHESTR(NPOIN),XFEM(NPOIN)
      DOUBLE PRECISION,INTENT(IN)    :: YFEM(NPOIN),TW(NPOIN)
      DOUBLE PRECISION,INTENT(IN)    :: TCR(NPOIN),VB(NPOIN),VZ(NPOIN)
      DOUBLE PRECISION,INTENT(IN)    :: WS(NPOIN),SUMPHW(NPOIN)
      DOUBLE PRECISION,INTENT(INOUT) :: THIFEM(NPOIN),THIFEMF(NPOIN)
      DOUBLE PRECISION,INTENT(INOUT) :: THIFEMS(NPOIN),ANFEM(NPOIN)
      DOUBLE PRECISION,INTENT(INOUT) :: DWB(NELEM),XP0(KNP),XP(KNP)
      DOUBLE PRECISION,INTENT(INOUT) :: UPX(KNP),UPY(KNP)
!
!-----------------------------------------------------------------------
!
      LOGICAL ITEFLAG,FLAGS,FLAGD
      INTEGER I,ITE,K,IE,IEB,K1,K2,K3,J1,J2,NELM
      DOUBLE PRECISION X1,X2,X3,Y1,Y2,Y3,HTEMP,UW,UC,USTAR,R,DPHI,DW,DT
      DOUBLE PRECISION TA
!
!-----------------------------------------------------------------------
!
      DT = TINTVL
      ITEFLAG = .TRUE.
      ITE = 0
      DO 40 WHILE (ITEFLAG)
        ITE = ITE + 1
          IF (ITE.GT.30) EXIT
          ITEFLAG = .FALSE.
          DO 30 I = 1, NPOIN
            IF (ISBORDER(I).GT.0) THEN
               ISBORDER(I) = 1
               ICEREGION(I) = 4
            ENDIF
!
            IF (TCR(I).LE.TC.AND.ISBORDER(I).EQ.0
     &        .AND.VB(I).GT.1.1*VZ(I).AND.WS(I).LT.VCRBOR) THEN
              FLAGS = .FALSE.
              IF ( ISBANK(I).EQ.1 ) THEN
                FLAGS = .TRUE.
              ELSE
                DO 20 K = 1, 10
                  IE = LINKED(K,I)
                  IF(IE.GT.0) THEN
                    IF(((ISBORDER(NODE1(IE)).GT.0.AND.
     &                   ISBORDER(NODE2(IE)).GT.0).OR.
     &                  (ISBORDER(NODE1(IE)).GT.0.AND.
     &                   ISBORDER(NODE3(IE)).GT.0).OR.
     &                  (ISBORDER(NODE2(IE)).GT.0.AND.
     &                   ISBORDER(NODE3(IE)).GT.0))) THEN
                      FLAGS = .TRUE.
                    ENDIF
                  ENDIF
 20             CONTINUE
              ENDIF
!
            IF ( FLAGS ) THEN
                ITEFLAG = .TRUE.
                THIFEMS(I) = HI0
                THIFEMF(I) = 0.0
                THIFEM(I) = THIFEMS(I) + THIFEMF(I)
                ANFEM(I) = ANMAXBORDER
                ISBORDER(I) = 1
                JAMFEM(I) = -1
                ICEREGION(I) = 4
            END IF
         END IF
 30   CONTINUE
 40   CONTINUE
!
      DO 60 I = 1, NPOIN
        J1 = 0
        J2 = 0
        IF (ISBORDER(I).EQ.0) THEN
          DO 50 K = 1, 10
            IE = LINKED(K,I)
            IF(IE.NE.0) THEN
              J1 = J1 + 2
              IF (ISBORDER(NODE1(IE)).GT.0) J2=J2+1
              IF (ISBORDER(NODE2(IE)).GT.0) J2=J2+1
              IF (ISBORDER(NODE3(IE)).GT.0) J2=J2+1
            END IF
 50       CONTINUE
          IF (J1.EQ.J2) THEN
            THIFEMS(I) = HI0
            THIFEMF(I) = 0.0
            THIFEM(I) = THIFEMS(I) + THIFEMF(I)
            ANFEM(I) = ANMAXBORDER
            ISBORDER(I) = 1
            JAMFEM(I) = -1
            ICEREGION(I) = 4
          END IF
        END IF
!
        FLAGS = .FALSE.
        IF (ISBANK(I).EQ.1.AND.ISBORDER(I).EQ.0) THEN
          DO 55 K = 1, 10
            IE = LINKED(K,I)
              IF(IE.EQ.0) GOTO 55
              IF((IE.GT.0).AND.((ISBORDER(NODE1(IE)).GT.0.AND.
     &              ISBORDER(NODE2(IE)).GT.0).OR.
     &          (ISBORDER(NODE1(IE)).GT.0.AND.
     &           ISBORDER(NODE3(IE)).GT.0).OR.
     &          (ISBORDER(NODE2(IE)).GT.0.AND.
     &           ISBORDER(NODE3(IE)).GT.0))) THEN
                FLAGS = .TRUE.
              END IF
 55       CONTINUE
          IF (FLAGS) THEN
            THIFEMS(I) = HI0
            THIFEMF(I) = 0.0
            THIFEM(I) = THIFEMS(I) + THIFEMF(I)
            ANFEM(I) = ANMAXBORDER
            ISBORDER(I) = 1
            JAMFEM(I) = -1
            ICEREGION(I) = 4
          END IF
         END IF
60    CONTINUE
!
      ITEFLAG = .TRUE.
      ITE = 0
      DO 100 WHILE (ITEFLAG)
          ITE = ITE + 1
          IF (ITE.GT.30) EXIT
          ITEFLAG = .FALSE.
          DO 90 I = 1, NPOIN
              J1 = 0
              J2 = 0
            IF (ISBORDER(I).EQ.0) THEN
                DO 91 K = 1, 10
                    IE = LINKED(K,I)
                    IF(IE.NE.0) THEN
                        J2 = 0
                        IF (ISBORDER(NODE1(IE)).GT.0) J2=J2+1
                        IF (ISBORDER(NODE2(IE)).GT.0) J2=J2+1
                        IF (ISBORDER(NODE3(IE)).GT.0) J2=J2+1
!
                        IF (J2.EQ.2) J1 = J1 +1
                    END IF
 91             CONTINUE
                IF (J1.GE.3) THEN
                  ITEFLAG = .TRUE.
                  THIFEMS(I) = HI0
                  THIFEMF(I) = 0.0
                  THIFEM(I) = THIFEMS(I) + THIFEMF(I)
                  ANFEM(I) = ANMAXBORDER
                  ISBORDER(I) = 1
                  JAMFEM(I) = -1
                  ICEREGION(I) = 4
                END IF
            END IF
!
            FLAGS = .FALSE.
            IF (ISBANK(I).EQ.1.AND.ISBORDER(I).EQ.0) THEN
              DO 95 K = 1, 10
                  IE = LINKED(K,I)
                  IF(IE.EQ.0) GOTO 95
                  IF((IE.GT.0).AND.((ISBORDER(NODE1(IE)).GT.0.AND.
     &           ISBORDER(NODE2(IE)).GT.0).OR.
     &          (ISBORDER(NODE1(IE)).GT.0.AND.
     &           ISBORDER(NODE3(IE)).GT.0).OR.
     &          (ISBORDER(NODE2(IE)).GT.0.AND.
     &           ISBORDER(NODE3(IE)).GT.0))) THEN
                    FLAGS = .TRUE.
                  END IF
 95           CONTINUE
              IF (FLAGS) THEN
                ITEFLAG = .TRUE.
                THIFEMS(I) = HI0
                THIFEMF(I) = 0.0
                THIFEM(I) = THIFEMS(I) + THIFEMF(I)
                ANFEM(I) = ANMAXBORDER
                ISBORDER(I) = 1
                JAMFEM(I) = -1
                ICEREGION(I) = 4
              END IF
            END IF
 90       CONTINUE
100       CONTINUE

      DO 80 I = 1,NPOIN
           J1 = 0
           J2 = 0
          IF (ISBORDER(I).GT.0) THEN
              DO 70 K = 1, 10
                  IE = LINKED(K,I)
                  IF(IE.NE.0) THEN
                      J1 = J1 + 3
                      IF (ISBORDER(NODE1(IE)).GT.0) J2=J2+1
                      IF (ISBORDER(NODE2(IE)).GT.0) J2=J2+1
                      IF (ISBORDER(NODE3(IE)).GT.0) J2=J2+1
                  END IF
 70           CONTINUE
              IF (J1.EQ.J2) THEN
                  ISBORDER(I) = 3
                  JAMFEM(I) = -3
              END IF
          END IF
 80      CONTINUE

!----------------------------------------------------------------------
!     DYNAMIC BORDER ICE
!
      UC = VCRBOM
      DO 31 I = 1, NPOIN
        IEB = 0
        IF (ANFEM(I).GT.0.0.AND.THIFEM(I).GT.0.0) THEN
            UW = SQRT(U(I) * U(I) + V(I) * V(I)) + 1.0E-6
            USTAR = UW / UC
            USTAR = AMAX1(USTAR,0.175)
            R = 14.1 * USTAR ** (-0.93) * ANFEM(I) ** 1.08
            TA = TAIR%R(I)
            DPHI = HWA*(TW(I) - TA)
            DW = DPHI * R / (RHOW * XLATEN) * DT
        ELSE
            DW = 0.0
        END IF
!
        IF (ISBORDER(I).EQ.1.AND.USTAR.LT.1.0) THEN
            FLAGD = .FALSE.
            HTEMP = 0.0
            DO 21 K = 1, 10
                IE = LINKED(K,I)
                IF (IE.GT.0) THEN
                K1 = NODE1(IE)
                K2 = NODE2(IE)
                K3 = NODE3(IE)
                X1 = XFEM(K1)
                Y1 = YFEM(K1)
                X2 = XFEM(K2)
                Y2 = YFEM(K2)
                X3 = XFEM(K3)
                Y3 = YFEM(K3)
                IF ((ISBORDER(K1).GT.0.AND.ISBORDER(K2).GT.0).OR.
     &               (ISBANK(K1).GT.0.AND.ISBANK(K2).GT.0).OR.
     &              (ISBORDER(K1).GT.0.AND.ISBANK(K2).GT.0).OR.
     &              (ISBANK(K1).GT.0.AND.ISBORDER(K2).GT.0)) THEN
!                   CALL HEIGHT_ICE2D(X3,X1,X2,Y3,Y1,Y2,HTEMP)
                    IEB = IE
                    DWB(IE) = DWB(IE) + DW
                    FLAGD = .TRUE.
            ELSEIF ((ISBORDER(K1).GT.0.AND.ISBORDER(K3).GT.0).OR.
     &               (ISBANK(K1).GT.0.AND.ISBANK(K3).GT.0).OR.
     &              (ISBORDER(K1).GT.0.AND.ISBANK(K3).GT.0).OR.
     &              (ISBANK(K1).GT.0.AND.ISBORDER(K3).GT.0)) THEN
!                   CALL HEIGHT_ICE2D(X2,X3,X1,Y2,Y3,Y1,HTEMP)
                    IEB = IE
                    DWB(IE) = DWB(IE) + DW
                    FLAGD = .TRUE.
            ELSEIF ((ISBORDER(K2).GT.0.AND.ISBORDER(K3).GT.0).OR.
     &            (ISBANK(K2).GT.0.AND.ISBANK(K3).GT.0).OR.
     &               (ISBORDER(K2).GT.0.AND.ISBANK(K3).GT.0).OR.
     &              (ISBANK(K2).GT.0.AND.ISBORDER(K3).GT.0)) THEN
!                    CALL HEIGHT_ICE2D(X1,X2,X3,Y1,Y2,Y3,HTEMP)
                    IEB = IE
                    DWB(IE) = DWB(IE) + DW
                    FLAGD = .TRUE.
            END IF
        END IF
 21     CONTINUE
!
!
      IF(IEB.GT.0) THEN
          IF ( FLAGD.AND.DWB(IEB).GE.HTEMP ) THEN
              THIFEMS(I) = THIFEMS(I) * ANFEM(I) / ANMAXBORDER
              THIFEMF(I) = THIFEMF(I) * ANFEM(I) / ANMAXBORDER
              THIFEM(I) = THIFEMS(I) + THIFEMF(I)
              ANFEM(I) = ANMAXBORDER
              DWB(IEB) = 0.0
              ISBORDER(I) = 1
              JAMFEM(I) = -1
              ICEREGION(I) = 3
          DO 25 K = 1, KNP
            NELM = NPARELM(K)
            IF (NELM.EQ.IEB) THEN
              UPX(K) = 0.0
               UPY(K) = 0.0
               XP0(K) = -100000.0
               XP(K) = -100000.0
           END IF
 25        CONTINUE
         END IF
        END IF
      END IF
 31   CONTINUE

      DO 81 I = 1, NPOIN
         J1 = 0
         J2 = 0
        IF (ISBORDER(I).GT.0) THEN
            DO 71 K = 1, 10
                IE = LINKED(K,I)
                IF(IE.NE.0) THEN
                    J1 = J1 + 3
                   IF (ISBORDER(NODE1(IE)).GT.0) J2=J2+1
                   IF (ISBORDER(NODE2(IE)).GT.0) J2=J2+1
                   IF (ISBORDER(NODE3(IE)).GT.0) J2=J2+1
                END IF
 71         CONTINUE
          IF (J1.EQ.J2) THEN
            ISBORDER(I) = 3
            JAMFEM(I) = -3
          END IF
     END IF
 81  CONTINUE
!
      RETURN
      END SUBROUTINE BORDERICE_ICE2D
