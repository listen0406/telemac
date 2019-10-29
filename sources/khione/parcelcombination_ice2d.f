!                    *****************
                 SUBROUTINE PARCELCOMBINATION_ICE2D
!                    *****************
!
     &(KNP,NTOTALPARCELS,NELEM,XP,YP,UPX,UPY,HPX,HPY,UM
     & ,ANP,THI0P,
     & THIPS,THIPF,IDELTA,PM,
     & IPBOOM,PMS,PMF,AREAP,ICETYPEP,ICEORGP,NPARELM,EP,TISP,TIPP,NSORT,
     & NPOUT,STRFX,STRFY,SIGXX,SIGYY,SIGXY,UPXW,UPYW,HHPK,THIP,DUDXT,
     & DUDYT,DVDXT,DVDYT,DUDYDVDXT,KSTRESSSTATE,XP0,YP0,UPX0,UPY0,
     & NPARSINEL,UM0)

      USE DECLARATIONS_KHIONE,ONLY: HPI0,RHOICE,THI0,AN0,EF
      IMPLICIT NONE
      INTEGER, INTENT(IN) :: NELEM
      INTEGER, INTENT(INOUT) ::KNP,NTOTALPARCELS,ICETYPEP(KNP),
     &                        ICEORGP(KNP),IDELTA(KNP),
     &                        NPARELM(KNP),NSORT(KNP),IPBOOM(KNP),
     &                        KSTRESSSTATE(KNP),NPOUT(KNP),
     &                        NPARSINEL(NELEM)
      DOUBLE PRECISION, INTENT(INOUT) ::  XP(KNP),
     & YP(KNP),UPX(KNP),UPY(KNP),HPX(KNP),HPY(KNP),
     & UM(KNP),ANP(KNP),THI0P(KNP),THIPS(KNP),THIPF(KNP),
     & PMS(KNP),PMF(KNP),AREAP(KNP),EP(KNP),TISP(KNP),
     & TIPP(KNP),HHPK(KNP),XP0(KNP),YP0(KNP),STRFX(KNP),
     & STRFY(KNP),UPX0(KNP),UPY0(KNP),PM(KNP),DUDXT(KNP),
     & DUDYT(KNP),
     & DVDXT(KNP),DVDYT(KNP),DUDYDVDXT(KNP),SIGXX(KNP),
     & SIGYY(KNP),
     & SIGXY(KNP),UPXW(KNP),UPYW(KNP),THIP(KNP),UM0(KNP)

      DOUBLE PRECISION HI,CI,PMK,UPI,PMOPE,HPMIN,CMR(NELEM),PMKNEW
      INTEGER I,K,KBB,OPE,NIE,OPERATEDPARINELE(NELEM)

      HI = THI0
      CI = AN0
      HPMIN = AMIN1(HPI0/100.0,1.0)
      DO 10 I = 1, NELEM
          CMR(I) = RHOICE * HI * CI * HPI0 * HPI0
          OPERATEDPARINELE(I) = 0
 10   CONTINUE

      DO 20 K = 1, KNP
     	   NIE = NPARELM(K)
         IF (NIE.GE.1.AND.NIE.LE.NELEM) THEN
          IF(NPARSINEL(NIE).GT.1) THEN
            PMK = PMS(K) + PMF(K)
            UPI = UPX(K) * UPX(K) + UPY(K) * UPY(K)
            OPE = OPERATEDPARINELE(NIE)
           IF (OPE.EQ.0) THEN
               UPX0(K) = UPX0(K) * PMK
               UPY0(K) = UPY0(K) * PMK
               UPX(K) = UPX(K) * PMK
	              UPY(K) = UPY(K) * PMK
	              XP(K) = XP(K) * PMK
	              YP(K) = YP(K) * PMK
	              XP0(K) = XP0(K) * PMK
               YP0(K) = YP0(K) * PMK
               ANP(K) = ANP(K) * AREAP(K)
               UM(K) = UM(K) * AREAP(K)
               UM0(K) = UM0(K) * AREAP(K)
               OPERATEDPARINELE(NIE) = K
	          ELSEIF (OPE.GT.0) THEN

            PMOPE = PMS(OPE) + PMF(OPE)
	           IF ( PMOPE.LT.CMR(NIE).OR.PMK.LT.CMR(NIE))THEN
                 IF ( PMOPE.GE.PMK) THEN
                    UPX0(OPE) = UPX0(OPE) + UPX0(K) * PMK
                    UPY0(OPE) = UPY0(OPE) + UPY0(K) * PMK
                    UPX(OPE) = UPX(OPE) + UPX(K) * PMK
                    UPY(OPE) = UPY(OPE) + UPY(K) * PMK
                    XP(OPE) = XP(OPE) + XP(K) * PMK
                    YP(OPE) = YP(OPE) + YP(K) * PMK
                    XP0(OPE) = XP0(OPE) + XP0(K) * PMK
                    YP0(OPE) = YP0(OPE) + YP0(K) * PMK
                    ANP(OPE) = ANP(OPE) + ANP(K) * AREAP(K)
                    UM(OPE) = UM(OPE) + UM(K) * AREAP(K)
                    UM0(OPE) = UM0(OPE) + UM0(K) * AREAP(K)
                    AREAP(OPE) = AREAP(OPE) + AREAP(K)
                    PMS(OPE) = PMS(OPE) + PMS(K)
                    PMF(OPE)  = PMF(OPE) + PMF(K)
                    UPX(K) = 0.0
                    UPY(K) = 0.0
                    XP0(K) = -100000.0
                    XP(K) = -100000.0
	                ELSE
                    UPX0(K) = UPX0(OPE) + UPX0(K) * PMK
                    UPY0(K) = UPY0(OPE) + UPY0(K) * PMK
                    UPX(K) = UPX(OPE) + UPX(K) * PMK
                    UPY(K) = UPY(OPE) + UPY(K) * PMK
                    XP(K) = XP(OPE) + XP(K) * PMK
                    YP(K) = YP(OPE) + YP(K) * PMK
                    XP0(K) = XP0(OPE) + XP0(K) * PMK
                    YP0(K) = YP0(OPE) + YP0(K) * PMK
                    ANP(K) = ANP(OPE) + ANP(K) * AREAP(K)
                    UM(K) = UM(OPE) + UM(K) * AREAP(K)
                    UM0(K) = UM0(OPE) + UM0(K) * AREAP(K)
                    AREAP(K) = AREAP(OPE) + AREAP(K)
                    PMS(K) = PMS(OPE) + PMS(K)
                    PMF(K)  = PMF(OPE) + PMF(K)
                    UPX(OPE) = 0.0
                    UPY(OPE) = 0.0
                    XP0(OPE) = -100000.0
                    XP(OPE) = -100000.0
                    OPE = K
                    OPERATEDPARINELE(NIE) = K
                 ENDIF

	            PMKNEW = PMS(OPE) + PMF(OPE)
	            IF (PMKNEW.GE.CMR(NIE)) THEN
	               UPX0(OPE) = UPX0(OPE) / PMKNEW
	               UPY0(OPE) = UPY0(OPE) / PMKNEW
	               UPX(OPE) = UPX(OPE) / PMKNEW
	               UPY(OPE) = UPY(OPE) / PMKNEW
	               XP0(OPE) = XP0(OPE) / PMKNEW
	               YP0(OPE) = YP0(OPE) / PMKNEW
	               XP(OPE) = XP(OPE) / PMKNEW
	               YP(OPE) = YP(OPE) / PMKNEW
	               ANP(OPE) = ANP(OPE) / AREAP(OPE)
	               UM(OPE) = UM(OPE) / AREAP(OPE)
	               UM0(OPE) = UM0(OPE) / AREAP(OPE)
	               THIPS(OPE) = PMS(OPE)/RHOICE/AREAP(OPE)/ANP(OPE)
	               THIPF(OPE) = PMF(OPE)/RHOICE/AREAP(OPE)/(1 - EF)
     &                       /ANP(OPE)
	               HPX(OPE) = SQRT( AREAP(OPE) )
		              HPX(OPE) = AMAX1 (HPX(OPE),HPMIN)
	               HPX(OPE) = AMIN1 (HPX(OPE),2.0*HPI0)
	               HPY(OPE) = HPX(OPE)
	               OPERATEDPARINELE(NIE) = 0
             ENDIF
            ENDIF
           ENDIF
         ENDIF
         ENDIF
 20	   CONTINUE

      DO 30 K = 1, KNP
        NIE = NPARELM(K)
        IF (NIE.GE.1.AND.NIE.LE.NELEM) THEN
            IF(NPARSINEL(NIE).GT.1) THEN
              OPE = OPERATEDPARINELE(NIE)
              IF (K.EQ.OPE) THEN
               PMKNEW = PMS(OPE) + PMF(OPE)
               UPX0(OPE) = UPX0(OPE) / PMKNEW
               UPY0(OPE) = UPY0(OPE) / PMKNEW
               UPX(OPE) = UPX(OPE) / PMKNEW
               UPY(OPE) = UPY(OPE) / PMKNEW
               XP0(OPE) = XP0(OPE) / PMKNEW
               YP0(OPE) = YP0(OPE) / PMKNEW
               XP(OPE) = XP(OPE) / PMKNEW
               YP(OPE) = YP(OPE) / PMKNEW
               ANP(OPE) = ANP(OPE) / AREAP(OPE)
               UM(OPE) = UM(OPE) / AREAP(OPE)
               UM0(OPE) = UM0(OPE) / AREAP(OPE)
               THIPS(OPE) = PMS(OPE) / RHOICE / AREAP(OPE) / ANP(OPE)
               THIPF(OPE) = PMF(OPE)/RHOICE/AREAP(OPE)/(1 - EF)/ANP(OPE)
               HPX(OPE) = SQRT( AREAP(OPE) )
               HPX(OPE) = AMAX1 (HPX(OPE),HPMIN)
               HPX(OPE) = AMIN1 (HPX(OPE),2.0*HPI0)
               HPY(OPE) = HPX(OPE)
               OPERATEDPARINELE(NIE) = 0
              ENDIF
            ENDIF
        ENDIF
 30	CONTINUE

	     KBB=0
      DO K = 1, KNP
         IF (XP(K).EQ.-100000.) THEN
            KBB=KBB+1
         END IF
      END DO

      IF (KBB.GT.0) THEN
          CALL REPLACE_ICE2D
     &(KBB,KNP,XP,YP,UPX,UPY,HPX,HPY,UM,ANP,THI0P,THIPS,THIPF,IDELTA,PM,
     & IPBOOM,PMS,PMF,AREAP,ICETYPEP,ICEORGP,NPARELM,EP,TISP,TIPP,NSORT,
     & NPOUT,STRFX,STRFY,SIGXX,SIGYY,SIGXY,UPXW,UPYW,HHPK,THIP,DUDXT,
     & DUDYT,DVDXT,DVDYT,DUDYDVDXT,KSTRESSSTATE,XP0,YP0,UPX0,UPY0)
          NTOTALPARCELS = NTOTALPARCELS - KBB
      END IF

      CALL HEAP_ICE2D(XP,KNP,NSORT)

      RETURN
      END SUBROUTINE PARCELCOMBINATION_ICE2D
