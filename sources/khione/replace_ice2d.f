!                    *****************
                  SUBROUTINE REPLACE_ICE2D
!                    *****************
!
     &(KBB,KNP,XP,YP,UPX,UPY,HPX,HPY,UM,ANP,THI0P,THIPS,THIPF,IDELTA,PM,
     & IPBOOM,PMS,PMF,AREAP,ICETYPEP,ICEORGP,NPARELM,EP,TISP,TIPP,NSORT,
     & NPOUT,STRFX,STRFY,SIGXX,SIGYY,SIGXY,UPXW,UPYW,HHPK,THIP,DUDXT,
     & DUDYT,DVDXT,DVDYT,DUDYDVDXT,KSTRESSSTATE,XP0,YP0,UPX0,UPY0)

      IMPLICIT NONE
      INTEGER, INTENT(INOUT) :: KNP,KBB,ICETYPEP(KNP),ICEORGP(KNP),
     &                          IDELTA(KNP),NPARELM(KNP),NSORT(KNP),
     &                          KSTRESSSTATE(KNP),NPOUT(KNP),IPBOOM(KNP)
      DOUBLE PRECISION, INTENT(INOUT) :: XP(KNP),
     & YP(KNP),UPX(KNP),UPY(KNP),HPX(KNP),HPY(KNP),
     & UM(KNP),ANP(KNP),THI0P(KNP),THIPS(KNP),THIPF(KNP),
     & PMS(KNP),PMF(KNP),AREAP(KNP),EP(KNP),TISP(KNP),
     & TIPP(KNP),HHPK(KNP),XP0(KNP),YP0(KNP),STRFX(KNP),
     & STRFY(KNP),UPX0(KNP),UPY0(KNP),PM(KNP),DUDXT(KNP),DUDYT(KNP),
     & DVDXT(KNP),DVDYT(KNP),DUDYDVDXT(KNP),SIGXX(KNP),SIGYY(KNP),
     & SIGXY(KNP),
     & UPXW(KNP),UPYW(KNP),THIP(KNP)

      INTEGER K,K1
!     TAKE OUT THE OUTSIED PARCELS

      K1 = 0
      DO 10 K = 1, KNP
         IF (XP(K).NE.-100000.) THEN
            K1=K1+1
            NSORT(K1)=K1
          IF(K.NE.K1) THEN
            XP(K1)=XP(K)
            YP(K1)=YP(K)
            XP0(K1)=XP0(K)
            YP0(K1)=YP0(K)
            UPX(K1)=UPX(K)
            UPY(K1)=UPY(K)
            UPX0(K1)=UPX0(K)
            UPY0(K1)=UPY0(K)
            HPX(K1)=HPX(K)
            HPY(K1)=HPY(K)
!            HPX0(K1)=HPX0(K)
!            HPY0(K1)=HPY0(K)
            UM(K1)=UM(K)
            ANP(K1)=ANP(K)
            THIP(K1)=THIP(K)
            IDELTA(K1)=IDELTA(K)
            IPBOOM(K1)=IPBOOM(K)
            NPOUT(K1)=NPOUT(K)
            STRFX(K1)=STRFX(K)
            STRFY(K1)=STRFY(K)
            SIGXX(K1)=SIGXX(K)
            SIGYY(K1)=SIGYY(K)
            SIGXY(K1)=SIGXY(K)
            UPXW(K1)=UPXW(K)
            UPYW(K1)=UPYW(K)
            HHPK(K1)=HHPK(K)
            NPARELM(K1)=NPARELM(K)
            DUDXT(K1)=DUDXT(K)
            DUDYT(K1)=DUDYT(K)
            DVDXT(K1)=DVDXT(K)
            DVDYT(K1)=DVDYT(K)
!            IDV(K1)=IDV(K)
            AREAP(K1)=AREAP(K)
            THIPS(K1)=THIPS(K)
            THIPF(K1)=THIPF(K)
            PM(K1)=PM(K)
            PMF(K1)=PMF(K)
            PMS(K1)=PMS(K)
            THI0P(K1)=THI0P(K)
            TISP(K1)=TISP(K)
            TIPP(K1)=TIPP(K)
            ICETYPEP(K1)=ICETYPEP(K)
            EP(K1) = EP(K)
            ICEORGP(K1) = ICEORGP(K)
            DUDYDVDXT(K1) = DUDYDVDXT(K)
            KSTRESSSTATE(K1) = KSTRESSSTATE(K)
         END IF
       END IF
   10 CONTINUE
      KNP=KNP-KBB

      RETURN
      END SUBROUTINE REPLACE_ICE2D