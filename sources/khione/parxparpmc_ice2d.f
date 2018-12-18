!                    *****************
                  SUBROUTINE PARXPARPMC_ICE2D
!                    *****************
!
     &(KNP,XP,YP,UPX,UPY,HPX,HPY,UM,ANP,THI0P,THIPS,THIPF,NAPHABM,NELEM,
     & NAPHA,PMS,PMF,IDELTA,PM,AREAP,NSORT,XFEM,YFEM,IPBOOM,VB,VZ,
     & NODE1,NODE2,NODE3,NPOIN,ICETYPEP,ICEORGP,NPARELM,EP,TISP,TIPP,
     & NPOUT,STRFX,STRFY,SIGXX,SIGYY,SIGXY,UPXW,UPYW,HHPK,THIP,DUDXT,
     & DUDYT,DVDXT,DVDYT,DUDYDVDXT,KSTRESSSTATE,XP0,YP0,UPX0,UPY0)

      USE DECLARATIONS_RICE2D,ONLY: NLB,KLB,KLE,NODELB,NBM,XBM,YBM,
     &                              AN0,ANMAX,ANMAXFRA,ANMAXSKIM,
     &                              EF,HPI0,RHOICE,THI0,PAPHA1,PAPHA2,
     &                              PARDIS,PAPHABM1,PAPHABM2,PARDISBM
      IMPLICIT NONE
      INTEGER,INTENT(IN) :: NELEM,NPOIN,
     &                      NAPHABM(KNP,2),
     &                      IPBOOM(KNP),NODE1(NELEM),NODE2(NELEM),
     &                      NODE3(NELEM),NAPHA(KNP)
      INTEGER, INTENT(INOUT) :: KNP,ICETYPEP(KNP),ICEORGP(KNP),
     &                        NPARELM(KNP),NSORT(KNP),KSTRESSSTATE(KNP),
     &  IDELTA(KNP),NPOUT(KNP)
      DOUBLE PRECISION,INTENT(IN) :: XFEM(NPOIN),YFEM(NPOIN),
     &                               VB(NPOIN),VZ(NPOIN)
      DOUBLE PRECISION,INTENT(INOUT) :: UM(KNP),ANP(KNP),THIPS(KNP),
     &                                  THIPF(KNP),AREAP(KNP),XP(KNP),
     &                                  YP(KNP),HPX(KNP),HPY(KNP),
     &                               THI0P(KNP),PMS(KNP),PMF(KNP),
     &                                  UPX(KNP),UPY(KNP),EP(KNP),
     & TISP(KNP),
     & TIPP(KNP),HHPK(KNP),XP0(KNP),YP0(KNP),STRFX(KNP),
     & STRFY(KNP),UPX0(KNP),UPY0(KNP),PM(KNP),DUDXT(KNP),
     & DUDYT(KNP),
     & DVDXT(KNP),DVDYT(KNP),DUDYDVDXT(KNP),SIGXX(KNP),
     & SIGYY(KNP),
     & SIGXY(KNP),
     & UPXW(KNP),UPYW(KNP),THIP(KNP)
      DOUBLE PRECISION:: CFH,UMPS,UMPF,XI,YI,HXI,HYI,DPX,DPY,XJ,YJ,HXJ,
     &                   HYJ,W,DX,X3,Y3,X4,Y4,S,XJ0,YJ0,VBAVE,VZAVE,DWX,
     &                   DWY,ANMAXP
      INTEGER I,I1,K,J,NXT,KNN,KNNBM1,KNNBM2,IMAGE,IMAGEBM,IB,IE,ICROSS,
     &        K1,K2,K3,KBB,N1,N2,NIE,J1

      CFH = 2.5

      DO 10 K = 1,KNP
        UMPS = 0.0
        UMPF = 0.0
        XI = XP(K)
        YI = YP(K)
        HXI = HPX(K)
        HYI = HPY(K)
        DPX = CFH * HPI0
        DPY = DPX
      DO 20 J = 1,KNP
          NXT = NSORT(J)
          XJ = XP(NXT)
          YJ = YP(NXT)
          HXJ = HPX(NXT)
          HYJ = HPY(NXT)
          DX = XI - XJ
          IF (DX.GT.DPX) GOTO 20
          IF (DX.LT.-DPX) GOTO 30
          IF (ABS(YI - YJ).GT.DPY) GOTO 20

          KNN = NAPHA(NXT)
          KNNBM1 = NAPHABM(NXT,1) !TK 11-2009 TWO IMAGES
          KNNBM2 = NAPHABM(NXT,2)
          IMAGE = 0
          IMAGEBM = 0

!  !CHECK IF THE PARCEL IS ON THE OPPOSITE OF A LAND BOUNDARY
          DO I1 = 1,NLB
            IB = KLB(I1)
            IE = KLE(I1)
            DO J1 = IB,IE - 1
              N1 = NODELB(J1)
              N2 = NODELB(J1 + 1)
              X3 = XFEM(N1)
              Y3 = YFEM(N1)
              X4 = XFEM(N2)
              Y4 = YFEM(N2)
              CALL CROSSINGCHECK_ICE2D(XI,YI,XJ,YJ,X3,Y3,X4,Y4,ICROSS)
              IF (ICROSS.EQ.1) GO TO 20
            ENDDO
          ENDDO
!         CHECK IF THE PARCEL IS ON THE OPPOSITE OF A BOOM
          DO I = 1,NBM
            X3 = XBM(1,I)
            Y3 = YBM(1,I)
            X4 = XBM(2,I)
            Y4 = YBM(2,I)
            CALL CROSSINGCHECK_ICE2D(XI,YI,XJ,YJ,X3,Y3,X4,Y4,ICROSS)
            IF (ICROSS.EQ.1) GO TO 20
          ENDDO

!       UPDATE DATA
          CALL KERNEL_ICE2D(XI,YI,XJ,YJ,HXI,HYI,HXJ,HYJ,W,DWX,DWY,0)
          UMPS = UMPS + PMS(NXT) * W
          UMPF = UMPF + PMF(NXT) * W

!      UPDATE IMAGE PARCEL DATA
          IF (KNN.NE.0) THEN
            S = PARDIS(KNN)
            XJ0 = XJ - 2.0 * S * PAPHA2(KNN)
            YJ0 = YJ + 2.0 * S * PAPHA1(KNN)
            CALL KERNEL_ICE2D(XI,YI,XJ0,YJ0,HXI,HYI,HXJ,HYJ,W,DWX,DWY,0)
            UMPS = UMPS + PMS(NXT) * W
            UMPF = UMPF + PMF(NXT) * W
          ENDIF

          IF (KNNBM1.NE.0.AND.IPBOOM(NXT).EQ.- 1) THEN !TK 11-2009 TWO IMAGES
            S = PARDISBM(KNNBM1)
            XJ0 = XJ - 2.0 * S * PAPHABM2(KNNBM1)
            YJ0 = YJ + 2.0 * S * PAPHABM1(KNNBM1)
            CALL KERNEL_ICE2D(XI,YI,XJ0,YJ0,HXI,HYI,HXJ,HYJ,W,DWX,DWY,0)
            UMPS = UMPS + PMS(NXT) * W
            UMPF = UMPF + PMF(NXT) * W
          ENDIF
          IF (KNNBM2.NE.0.AND.IPBOOM(NXT).EQ.- 1) THEN
            S = PARDISBM(KNNBM2)
            XJ0 = XJ - 2.0 * S * PAPHABM2(KNNBM2)
            YJ0 = YJ + 2.0 * S * PAPHABM1(KNNBM2)
            CALL KERNEL_ICE2D(XI,YI,XJ0,YJ0,HXI,HYI,HXJ,HYJ,W,DWX,DWY,0)
            UMPS = UMPS + PMS(NXT) * W
            UMPF = UMPF + PMF(NXT) * W
          ENDIF
   20   CONTINUE
   30   CONTINUE
!
!       - -- CALCULATE ICE CONCENTRATION AND THICKNESS
!       AREAP(K) = (PMS(K) + PMF(K)) / (UMPS + UMPF)
       AREAP(K) = PMS(K) / UMPS

      IF (PMS(K).LT.PMF(K)) THEN
        AREAP(K) = (PMF(K) + PMS(K)) / (UMPF + UMPS)
      ENDIF

      UMPF = PMF(K) / AREAP(K)

      THIPS(K) = THI0P(K)
      IF (THIPS(K).GT.0.0) THEN
        ANP(K) = UMPS / (THIPS(K) * RHOICE)
      ELSE
        WRITE(*,*) 'ERROR,PARCEL',K,'THI0P(',K,')=0'
        XP0(K) = -100000.0
        XP(K) = -100000.0
      ENDIF

!       FIND MAXIMUM CONCENTRATION
      NIE = NPARELM(K)
      IF (NIE.GE.1.AND.NIE.LE.NELEM) THEN
        K1 = NODE1(NIE)
        K2 = NODE2(NIE)
        K3 = NODE3(NIE)
!        TWAVE = (TW(K1) + TW(K2) + TW(K3)) / 3.0
!        TCRAVE = (TCR(K1) + TCR(K2) + TCR(K3)) / 3.0
        VBAVE = (VB(K1) + VB(K2) + VB(K3)) / 3.0
        VZAVE = (VZ(K1) + VZ(K2) + VZ(K3)) / 3.0
!        IF (TCRAVE.LT.0.0.AND.VBAVE.GT.VZAVE.AND.TWAVE.GT.0.0) THEN
        IF (VBAVE.GT.VZAVE) THEN
          ANMAXP = ANMAXSKIM
        ELSE
          ANMAXP = ANMAXFRA
        END IF
      ELSE
        WRITE(*,*) 'NO ELEMENT CONTAINS PARCEL ',K
        ANMAXP = AN0
        XP0(K) = -100000.0
        XP(K) = -100000.0
        UPX(K) = 0.0
        UPY(K) = 0.0
      END IF
!      FOR DYNAMIC ICE JAM,USE ANMAX
      IF (THIPS(K).GE.THI0) ANMAXP = ANMAX

      IF (ANP(K).GT.ANMAXP) THEN
        ANP(K) = ANMAXP
        THIPS(K) = UMPS / (RHOICE * ANMAXP)
      END IF

      THIPF(K) = UMPF / (RHOICE * ANP(K) * (1.0 - EF))

      IF ((THIPS(K) + THIPF(K)).GT.THI0) THEN
        ANP(K) = ANMAXP
        THIPS(K) = UMPS / (RHOICE * ANP(K))
        THIPF(K) = UMPF / (RHOICE * ANP(K) * (1.0 - EF))
      ENDIF

      UM(K) = UMPS + UMPF
   10 CONTINUE

      KBB = 0
      DO 35 K = 1,KNP
        IF (XP(K).EQ.-100000.0) THEN
          KBB = KBB + 1
        END IF
   35 CONTINUE

      IF(KBB.GT.0) THEN
         CALL REPLACE_ICE2D
     &(KBB,KNP,XP,YP,UPX,UPY,HPX,HPY,UM,ANP,THI0P,THIPS,THIPF,IDELTA,PM,
     & IPBOOM,PMS,PMF,AREAP,ICETYPEP,ICEORGP,NPARELM,EP,TISP,TIPP,NSORT,
     & NPOUT,STRFX,STRFY,SIGXX,SIGYY,SIGXY,UPXW,UPYW,HHPK,THIP,DUDXT,
     & DUDYT,DVDXT,DVDYT,DUDYDVDXT,KSTRESSSTATE,XP0,YP0,UPX0,UPY0)
         CALL HEAP_ICE2D(XP,KNP,NSORT)
      ENDIF

      RETURN
      END SUBROUTINE PARXPARPMC_ICE2D