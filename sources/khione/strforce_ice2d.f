!                    *****************
                  SUBROUTINE STRFORCE_ICE2D
!                    *****************
!
     &(KNP,SIGXX,SIGYY,SIGXY,STRFX,STRFY,THIP,UM,HPX,HPY,VIC,PM,ANP,
     & NSORT,PDWX,PDWY,AVISC,NXTP,MAXKRN,INTN)

      IMPLICIT NONE
      INTEGER, INTENT(IN) ::KNP,MAXKRN,INTN(KNP),NXTP(MAXKRN),NSORT(KNP)
      DOUBLE PRECISION, INTENT(IN) :: SIGXX(KNP),SIGYY(KNP),SIGXY(KNP),
     &                                 THIP(KNP),UM(KNP),PM(KNP),
     &                                 HPX(KNP),HPY(KNP),ANP(KNP),
     &                                 VIC(KNP)
      DOUBLE PRECISION, INTENT(IN) :: PDWX(MAXKRN),PDWY(MAXKRN),
     &                                AVISC(MAXKRN)
      DOUBLE PRECISION, INTENT(OUT) :: STRFX(KNP),STRFY(KNP)
      INTEGER I,J,K,KCNT,NXT,KONOFF,NONOFF
      DOUBLE PRECISION :: ANTHK,AVIC,SXXK,SYYK,SXYK,ANTHN,SXXN,SYYN,SXYN
     &                    ,UMKN,AVGH,DWX,DWY,FVIS,STRFX0,STRFY0

      DO 10 K = 1, KNP
!         STRFXP(K)=STRFX(K)
!         STRFYP(K)=STRFY(K)
         STRFX(K)=0.0
         STRFY(K)=0.0
  10  CONTINUE

      KCNT=0
      DO 100 I=1,KNP
         K=NSORT(I)
         ANTHK=ANP(K)*THIP(K)/UM(K)**2
         SXXK=SIGXX(K)*ANTHK
         SYYK=SIGYY(K)*ANTHK
         SXYK=SIGXY(K)*ANTHK
!--- SEARCHING NEIGHBORING PARCELS OF K
         DO 110 J = 1, INTN(K)
            KCNT=KCNT+1
            NXT=INT(NXTP(KCNT)/10)
            ANTHN=ANP(NXT)*THIP(NXT)/UM(NXT)**2
            SXXN=SIGXX(NXT)*ANTHN
            SYYN=SIGYY(NXT)*ANTHN
            SXYN=SIGXY(NXT)*ANTHN

            UMKN=(UM(K)+UM(NXT))/2.
            AVIC=(VIC(K)+VIC(NXT))/2.
            AVGH=AMIN1(0.5*(HPX(K)+HPX(NXT)),0.5*(HPY(K)+HPY(NXT)))
            KONOFF=1
            NONOFF=1

!            WRITE(*,'(12G12.4)') K,INTN(K),NXT,KCNT
!--- NXT-->K INTERPOLATION
            IF (MOD(NXTP(KCNT),10).EQ.1) THEN
               IF (KONOFF.EQ.1) THEN
                  DWX=PDWX(KCNT)
                  DWY=PDWY(KCNT)
                  FVIS=AVGH*AVIC*AVISC(KCNT)/UMKN
                  STRFX0=PM(NXT)*((SXXN+SXXK-FVIS)*DWX+(SXYN+SXYK)*DWY)
                  STRFY0=PM(NXT)*((SYYN+SYYK-FVIS)*DWY+(SXYN+SXYK)*DWX)
                  STRFX(K)=STRFX(K)+STRFX0
                  STRFY(K)=STRFY(K)+STRFY0
               ENDIF
               KCNT=KCNT+1
            ENDIF
!--- K-->NXT INTERPOLATION
            IF (MOD(NXTP(KCNT),10).EQ.2) THEN
               IF (NONOFF.EQ.1) THEN
                  DWX=PDWX(KCNT)
                  DWY=PDWY(KCNT)
                  FVIS=AVGH*AVIC*AVISC(KCNT)/UMKN
                  STRFX0=PM(K)*((SXXN+SXXK-FVIS)*DWX+(SXYN+SXYK)*DWY)
                  STRFY0=PM(K)*((SYYN+SYYK-FVIS)*DWY+(SXYN+SXYK)*DWX)
                  STRFX(NXT)=STRFX(NXT)-STRFX0
                  STRFY(NXT)=STRFY(NXT)-STRFY0
               ENDIF
               KCNT=KCNT+1
            ENDIF
!--- K'-->NXT INTERPOLATION
            IF (MOD(NXTP(KCNT),10).EQ.3) THEN
               IF (NONOFF.EQ.1) THEN
                  DWX=PDWX(KCNT)
                  DWY=PDWY(KCNT)
                  FVIS=AVGH*AVIC*AVISC(KCNT)/UMKN
                  STRFX0=PM(K)*((SXXN+SXXK-FVIS)*DWX+(SXYN-SXYK)*DWY)
                  STRFY0=PM(K)*((SYYN+SYYK-FVIS)*DWY+(SXYN-SXYK)*DWX)
                  STRFX(NXT)=STRFX(NXT)-STRFX0
                  STRFY(NXT)=STRFY(NXT)-STRFY0
               ENDIF
               KCNT=KCNT+1
            ENDIF
            IF (MOD(NXTP(KCNT),10).EQ.4) THEN
               IF (NONOFF.EQ.1) THEN
                  DWX=PDWX(KCNT)
                  DWY=PDWY(KCNT)
                  FVIS=AVGH*AVIC*AVISC(KCNT)/UMKN
                  STRFX0=PM(K)*((SXXN+SXXK-FVIS)*DWX+(SXYN-SXYK)*DWY)
                  STRFY0=PM(K)*((SYYN+SYYK-FVIS)*DWY+(SXYN-SXYK)*DWX)
                  STRFX(NXT)=STRFX(NXT)-STRFX0
                  STRFY(NXT)=STRFY(NXT)-STRFY0
               ENDIF
               KCNT=KCNT+1
            ENDIF
            IF (MOD(NXTP(KCNT),10).EQ.7) THEN
!               SECOND IMAGINARY PARCEL FOR BOOM
               IF (K.NE.NXT) THEN
               IF (KONOFF.EQ.1) THEN
                  DWX=PDWX(KCNT)
                  DWY=PDWY(KCNT)
                  FVIS=AVGH*AVIC*AVISC(KCNT)/UMKN
                  SXYN=-SXYN
                  STRFX0=PM(NXT)*((SXXN+SXXK-FVIS)*DWX+(SXYN+SXYK)*DWY)
                  STRFY0=PM(NXT)*((SYYN+SYYK-FVIS)*DWY+(SXYN+SXYK)*DWX)
                  STRFX(K)=STRFX(K)+STRFX0
                  STRFY(K)=STRFY(K)+STRFY0
               ENDIF
               END IF
               KCNT=KCNT+1
            ENDIF
!--- NXT'-->K INTERPOLATION
            IF (MOD(NXTP(KCNT),10).EQ.5) THEN
               IF (K.NE.NXT) THEN
               IF (KONOFF.EQ.1) THEN
                  DWX=PDWX(KCNT)
                  DWY=PDWY(KCNT)
                  FVIS=AVGH*AVIC*AVISC(KCNT)/UMKN
                  SXYN=-SXYN
                  STRFX0=PM(NXT)*((SXXN+SXXK-FVIS)*DWX+(SXYN+SXYK)*DWY)
                  STRFY0=PM(NXT)*((SYYN+SYYK-FVIS)*DWY+(SXYN+SXYK)*DWX)
                  STRFX(K)=STRFX(K)+STRFX0
                  STRFY(K)=STRFY(K)+STRFY0
               ENDIF
               END IF
               KCNT=KCNT+1
            ENDIF
            IF (MOD(NXTP(KCNT),10).EQ.6) THEN
               IF (K.NE.NXT) THEN
               IF (KONOFF.EQ.1) THEN
                  DWX=PDWX(KCNT)
                  DWY=PDWY(KCNT)
                  FVIS=AVGH*AVIC*AVISC(KCNT)/UMKN
                  SXYN=-SXYN
                  STRFX0=PM(NXT)*((SXXN+SXXK-FVIS)*DWX+(SXYN+SXYK)*DWY)
                  STRFY0=PM(NXT)*((SYYN+SYYK-FVIS)*DWY+(SXYN+SXYK)*DWX)
                  STRFX(K)=STRFX(K)+STRFX0
                  STRFY(K)=STRFY(K)+STRFY0
               ENDIF
               END IF
               KCNT=KCNT+1
            ENDIF
            IF (MOD(NXTP(KCNT),10).EQ.8) THEN
!               SECOND IMAGINARY PARCEL FOR BOOM
               IF (K.NE.NXT) THEN
               IF (KONOFF.EQ.1) THEN
                  DWX=PDWX(KCNT)
                  DWY=PDWY(KCNT)
                  FVIS=AVGH*AVIC*AVISC(KCNT)/UMKN
                  SXYN=-SXYN
                  STRFX0=PM(NXT)*((SXXN+SXXK-FVIS)*DWX+(SXYN+SXYK)*DWY)
                  STRFY0=PM(NXT)*((SYYN+SYYK-FVIS)*DWY+(SXYN+SXYK)*DWX)
                  STRFX(K)=STRFX(K)+STRFX0
                  STRFY(K)=STRFY(K)+STRFY0
               ENDIF
               END IF
               KCNT=KCNT+1
            ENDIF

            KCNT=KCNT-1
  110    CONTINUE
  100 CONTINUE

      DO 200 K = 1, KNP
         STRFX(K)=STRFX(K)*UM(K)
         STRFY(K)=STRFY(K)*UM(K)
  200 CONTINUE

      RETURN
      END SUBROUTINE STRFORCE_ICE2D