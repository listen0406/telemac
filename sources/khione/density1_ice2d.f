!                    *****************
                  SUBROUTINE DENSITY1_ICE2D
!                    *****************
!
     &(KNP,UM,NSORT,XP,YP,HPX,HPY,NAPHA,NAPHABM,IPBOOM,PAPHA1,PAPHA2,
     & PARDIS,PAPHABM1,PAPHABM2,PARDISBM,MAXNBP,PM,ANP,THI0P,THIP,UM0,
     & INTN,DUDX,DUDY,DVDX,DVDY,DUDXT,DVDYT,DUDYDVDXT,MAXKRN,AVISC,
     & STRFX,STRFY,VIC,SIGXX,SIGYY,UPX,UPY,MNC,JOBON,TIMICE,
     & SIGXY,HYDROPR,KSTRESSSTATE,DELTATI,TMN,NXTP,PDWX,PDWY,PW)

      USE DECLARATIONS_KHIONE,ONLY:HPI0,RHOICE,ANMAX,NBM,XBM,YBM,GRAVT,
     &                             PHI,PJ,ROI
      IMPLICIT NONE
      INTEGER, INTENT(IN) ::KNP,NAPHA(KNP),NAPHABM(KNP,2),IPBOOM(KNP),
     &                      NSORT(KNP),MAXNBP,MAXKRN
      INTEGER, INTENT(OUT) :: INTN(KNP),NXTP(MAXKRN)
      INTEGER, INTENT(INOUT) :: MNC,JOBON,KSTRESSSTATE(KNP)
      DOUBLE PRECISION, INTENT(IN) :: PAPHA1(MAXNBP),PAPHA2(MAXNBP),
     &                                PARDIS(MAXNBP),PAPHABM1(MAXNBP),
     &                                PAPHABM2(MAXNBP),PARDISBM(MAXNBP),
     &                                PM(KNP),HPX(KNP),HPY(KNP),
     &                                XP(KNP),YP(KNP),THI0P(KNP),
     &                                STRFX(KNP),STRFY(KNP),
     &                                UPX(KNP),UPY(KNP),TIMICE,DELTATI
      DOUBLE PRECISION, INTENT(OUT) :: AVISC(MAXKRN),HYDROPR(KNP),
     &                                 PW(MAXKRN),
     &                                 PDWX(MAXKRN),PDWY(MAXKRN)
      DOUBLE PRECISION, INTENT(INOUT) :: UM(KNP),THIP(KNP),ANP(KNP),
     &                                   UM0(KNP),DUDX(KNP),DUDY(KNP),
     &                                   DVDX(KNP),DVDY(KNP),VIC(KNP),
     &                                  SIGXX(KNP),SIGYY(KNP),SIGXY(KNP)
     &                                  ,DUDXT(KNP),DVDYT(KNP),TMN,
     &                                  DUDYDVDXT(KNP)

      INTEGER I,J,K,M,KCNT,KN,KNBM_1,KNBM_2,KBOOM,KNN,KNNBM1,KNNBM2,
     &        KBOOMN,I1,ICROSS,NCASE
      DOUBLE PRECISION :: DHX,DHY,XI,YI,HXI,HYI,UPXK,UPYK,XI3,YI3,UPXK3,
     &                    UPYK3,XJ3,YJ3,S,XI0,YI0,VT,VN,UPXK0,UPYK0,XI2,
     &                    YI2,UPXK2,UPYK2,HXJ,HYJ,UPXN,UPYN,AVGH,X3,Y3,
     &                    X4,Y4,DOTP,DIV,DIS2,XVISC,PUXNK,PUYNK,W,DWX,
     &                    DWY,
     &                    DISIJX,DISIJY,XJ0,YJ0,UPXN0,
     &                    UPYN0,XJ2,YJ2,UPXN2,UPYN2,UPXN3,UPYN3,
     &                    ANEX,VE_KD,VE_KC,VE_K0,VE_Q,PI,POISSON_NU,E,
     &                    E_0,VE_K,VE_G,STRAIN_XX0,STRAIN_YY0,STRAIN_XY0
     &                    ,STRAIN_XX,STRAIN_YY,STRAIN_XY,XJ,YJ,
     &                    D_STRAIN_XX0,D_STRAIN_YY0,D_STRAIN_XY0,
     &                    STRESS_XX0,STRESS_YY0,STRESS_XY0,D11,D12,D21,
     &                    D22,D33,DETERM,DX,DY,STRESS_I_X,STRESS_I_Y,
     &                    STRESS_I_XY,STRESS_II_X,STRESS_II_Y,
     &                    STRESS_II_XY,STRAIN_RATE_XX,STRAIN_RATE_YY,
     &                    STRAIN_RATE_XY,HYDRO_PR,VE_PR,ZETA_0,ZETA_VE,
     &                    ETA_VE,STRESS_XX,STRESS_YY,STRESS_XY,STRESS_A,
     &                    STRESS_B,STRESS_I,STRESS_II,F_C,F_D,F_S,ELATA,
     &                    F_A,F_B,ANGLESTR,STRESS_1,STRESS_2,D1,D2,D3,
     &                    DFDX,DFDY,DFDXY,TOP,BOTTOM,DLAMDA,DSTRESS_XX,
     &                    DSTRESS_YY,DSTRESS_XY,VE_A,VE_B,TPCX1,TPCY1,
     &                    TPCX2,TPCY2,VSM,TPC,RNC,TP(KNP),TPG(KNP),CFH,
     &                    PR(KNP),F_E,F_F,CBETA,RNCMX,CALA,FDIV,FCOV

!      SUBROUTINE DENSITY(MNC,JOBON)
!C----------------------------------------------------------------------
!C	SPH CALCULATION OF PARCEL MASS DENSITY & VEP CONSTITUTIVE LAW FOR
!C	STRESSES.
!C----------------------------------------------------------------------
      PI  = 4.D0*ATAN(1.D0)
      CFH = 2.5
      CBETA = 1.0
      RNCMX = 1.0
      CALA = 1.0
      VSM = 1.0E-10

      DO 10 K = 1, KNP

         INTN(K)=0
         UM0(K)=UM(K)
         UM(K)=0.0
         DUDX(K)=0.0
         DUDY(K)=0.0
         DVDX(K)=0.0
         DVDY(K)=0.0
   10 CONTINUE

!C	UPDATE PARCEL DENSITY AND VELOCITY GRADIENT

      KCNT=0
      DO 300 I=1,KNP
         K=NSORT(I)
         DHX=CFH*HPI0
         DHY=DHX
         XI=XP(K)
         YI=YP(K)
         HXI=HPX(K)
         HYI=HPY(K)
         UPXK=UPX(K)
         UPYK=UPY(K)
         KN=NAPHA(K)
         KNBM_1=NAPHABM(K,1)
         KNBM_2=NAPHABM(K,2)
         KBOOM=IPBOOM(K)
         XI3=0.0;YI3=0;UPXK3=0;UPYK3=0;XJ3=0.0;YJ3=0

!C	FIND K' (IMAGE OF PARCEL K)

         IF (KN.NE.0) THEN
            S=PARDIS(KN)
            XI0=XI-2.0*S*PAPHA2(KN)
            YI0=YI+2.0*S*PAPHA1(KN)
            VT=UPXK*PAPHA1(KN)+UPYK*PAPHA2(KN)
            VN=-(-UPXK*PAPHA2(KN)+UPYK*PAPHA1(KN))
            UPXK0= VT*PAPHA1(KN)-VN*PAPHA2(KN)
            UPYK0=VT*PAPHA2(KN)+VN*PAPHA1(KN)
         ENDIF
         IF (KNBM_1.NE.0.AND.KBOOM.EQ.-1) THEN
!            IMAGINARY PARCEL FOR FIRST BOOM SECTION
            S=PARDISBM(KNBM_1)
            XI2=XI-2.0*S*PAPHABM2(KNBM_1)
            YI2=YI+2.0*S*PAPHABM1(KNBM_1)
            VT=UPXK*PAPHABM1(KNBM_1)+UPYK*PAPHABM2(KNBM_1)
            VN=-(-UPXK*PAPHABM2(KNBM_1)+UPYK*PAPHABM1(KNBM_1))
            UPXK2= VT*PAPHABM1(KNBM_1)-VN*PAPHABM2(KNBM_1)
            UPYK2=VT*PAPHABM2(KNBM_1)+VN*PAPHABM1(KNBM_1)
         ENDIF
         IF (KNBM_2.NE.0.AND.KBOOM.EQ.-1) THEN
!            IMAGINARY PARCEL FOR SECOND BOOM SECTION
            S=PARDISBM(KNBM_2)
            XI3=XI-2.0*S*PAPHABM2(KNBM_2)
            YI3=YI+2.0*S*PAPHABM1(KNBM_2)
            VT=UPXK*PAPHABM1(KNBM_2)+UPYK*PAPHABM2(KNBM_2)
            VN=-(-UPXK*PAPHABM2(KNBM_2)+UPYK*PAPHABM1(KNBM_2))
            UPXK3= VT*PAPHABM1(KNBM_2)-VN*PAPHABM2(KNBM_2)
            UPYK3=VT*PAPHABM2(KNBM_2)+VN*PAPHABM1(KNBM_2)
         ENDIF

         DO 400 J=I,KNP
            M=NSORT(J)
            XJ=XP(M)
            YJ=YP(M)
            DX=XJ-XI
            IF(DX.GT.DHX) GOTO 300
            DY=ABS(YJ-YI)
            IF(DY.GT.DHY) GOTO 400
            HXJ=HPX(M)
            HYJ=HPY(M)
            UPXN=UPX(M)
            UPYN=UPY(M)
            AVGH=AMIN1(0.5*(HXI+HXJ),0.5*(HYI+HYJ))
            KNN=NAPHA(M)
            KNNBM1=NAPHABM(M,1)
            KNNBM2=NAPHABM(M,2)
            KBOOMN=IPBOOM(M)

            ! DETERMINE IF PARCELS ARE ACROSS THE BOOM FROM EACH OTHER,
            ! IF THEY ARE THEY DO NOT INTERACT - IK 2010
            DO I1 = 1,NBM
                X3 = XBM(1,I1)
                Y3 = YBM(1,I1)
                X4 = XBM(2,I1)
                Y4 = YBM(2,I1)
                CALL CROSSINGCHECK_ICE2D(XI,YI,XJ,YJ,X3,Y3,X4,Y4,ICROSS)
                IF(ICROSS.EQ.1) GOTO 400
            ENDDO

            IF (KNN.NE.0.AND.KN.NE.0) THEN
               DOTP=PAPHA1(KN)*PAPHA1(KNN)+PAPHA2(KN)*PAPHA2(KNN)
               IF (DOTP.LT.0.) GO TO 400
            END IF
            IF (KNNBM1.NE.0.AND.KNBM_1.NE.0) THEN
               DOTP=PAPHABM1(KNBM_1)*PAPHABM1(KNNBM1)+
     &              PAPHABM2(KNBM_1)*PAPHABM2(KNNBM1)
               IF (DOTP.LT.0.) GO TO 400
            END IF
            IF (KNNBM2.NE.0.AND.KNBM_2.NE.0) THEN
               DOTP=PAPHABM1(KNBM_2)*PAPHABM1(KNNBM2)+
     &              PAPHABM2(KNBM_2)*PAPHABM2(KNNBM2)
               IF (DOTP.LT.0.) GO TO 400
            END IF

            INTN(K)=INTN(K)+1
            DIV=(UPXK-UPXN)*(XI-XJ)+(UPYK-UPYN)*(YI-YJ)
            DIS2=(XI-XJ)**2+(YI-YJ)**2
            XVISC=CALA*DIV/(DIS2+0.01*AVGH**2)
            CALL KERNEL_ICE2D(XI,YI,XJ,YJ,HXI,HYI,HXJ,HYJ,W,DWX,DWY,1)
            PUXNK=PM(M)*(UPXN-UPXK)/UM0(K)
            PUYNK=PM(M)*(UPYN-UPYK)/UM0(K)

!C	M TO K
!            WRITE(*,*) 'PM',PM(M),M,KCNT
            KCNT=KCNT+1
            CALL SETKRN_ICE2D(KCNT,M,W,DWX,DWY,1,PW,PDWX,PDWY,NXTP)
            AVISC(KCNT)=0.0
            IF(DIV.LT.0.0) AVISC(KCNT)=-XVISC
            DUDX(K)=DUDX(K)+PUXNK*DWX
            DUDY(K)=DUDY(K)+PUXNK*DWY
            DVDX(K)=DVDX(K)+PUYNK*DWX
            DVDY(K)=DVDY(K)+PUYNK*DWY
            UM(K)=UM(K)+PM(M)*W
!            WRITE(*,*) 'AVISC',AVISC(KCNT)
!C	K TO M
            KCNT=KCNT+1
            CALL SETKRN_ICE2D(KCNT,M,W,DWX,DWY,2,PW,PDWX,PDWY,NXTP)
            AVISC(KCNT)=0.0
            IF (DIV.LT.0.0) AVISC(KCNT)=-XVISC
            PUXNK=PM(K)*(UPXN-UPXK)/UM0(M)
            PUYNK=PM(K)*(UPYN-UPYK)/UM0(M)
            DUDX(M)=DUDX(M)+PUXNK*DWX
            DUDY(M)=DUDY(M)+PUXNK*DWY
            DVDX(M)=DVDX(M)+PUYNK*DWX
            DVDY(M)=DVDY(M)+PUYNK*DWY
            IF (M.NE.K) THEN
               UM(M)=UM(M)+PM(K)*W
            END IF

!C	K'S IMAGINE TO M

            IF (KN.NE.0) THEN
               DISIJX=ABS(XI0-XJ)
               DISIJY=ABS(YI0-YJ)
               IF (DISIJX.LE.DHX.AND.DISIJY.LE.DHY) THEN
                  CALL KERNEL_ICE2D
     &                (XI0,YI0,XJ,YJ,HXI,HYI,HXJ,HYJ,W,DWX,DWY,1)
                  KCNT=KCNT+1
                  CALL SETKRN_ICE2D
     &             (KCNT,M,W,DWX,DWY,3,PW,PDWX,PDWY,NXTP)
                  DIV=(UPXK0-UPXN)*(XI0-XJ)+(UPYK0-UPYN)*(YI0-YJ)
                  DIS2=(XI0-XJ)**2+(YI0-YJ)**2
                  XVISC=CALA*DIV/(DIS2+0.01*AVGH**2)
                  AVISC(KCNT)=0.0
                  IF (DIV.LT.0.0) AVISC(KCNT)=-XVISC
                  PUXNK=PM(K)*(UPXN-UPXK0)/UM0(M)
                  PUYNK=PM(K)*(UPYN-UPYK0)/UM0(M)
                  DUDX(M)=DUDX(M)+PUXNK*DWX
                  DUDY(M)=DUDY(M)+PUXNK*DWY
                  DVDX(M)=DVDX(M)+PUYNK*DWX
                  DVDY(M)=DVDY(M)+PUYNK*DWY
                  UM(M)=UM(M)+PM(K)*W
               ENDIF
            ENDIF

           IF (KNBM_1.NE.0.AND.KBOOM.EQ.-1) THEN
               DISIJX=ABS(XI2-XJ)
               DISIJY=ABS(YI2-YJ)
               IF (DISIJX.LE.DHX.AND.DISIJY.LE.DHY) THEN
                  CALL KERNEL_ICE2D
     &                 (XI2,YI2,XJ,YJ,HXI,HYI,HXJ,HYJ,W,DWX,DWY,1)
                  KCNT=KCNT+1
                  CALL SETKRN_ICE2D
     &                 (KCNT,M,W,DWX,DWY,4,PW,PDWX,PDWY,NXTP)
                  DIV=(UPXK2-UPXN)*(XI2-XJ)+(UPYK2-UPYN)*(YI2-YJ)
                  DIS2=(XI2-XJ)**2+(YI2-YJ)**2
                  XVISC=CALA*DIV/(DIS2+0.01*AVGH**2)
                  AVISC(KCNT)=0.0
                  IF(DIV.LT.0.0) AVISC(KCNT)=-XVISC
                  PUXNK=PM(K)*(UPXN-UPXK2)/UM0(M)
                  PUYNK=PM(K)*(UPYN-UPYK2)/UM0(M)
                  DUDX(M)=DUDX(M)+PUXNK*DWX
                  DUDY(M)=DUDY(M)+PUXNK*DWY
                  DVDX(M)=DVDX(M)+PUYNK*DWX
                  DVDY(M)=DVDY(M)+PUYNK*DWY
                  UM(M)=UM(M)+PM(K)*W
               ENDIF
            ENDIF

            IF (KNBM_2.NE.0.AND.KBOOM.EQ.-1) THEN
               DISIJX=ABS(XI3-XJ)
               DISIJY=ABS(YI3-YJ)
               IF (DISIJX.LE.DHX.AND.DISIJY.LE.DHY) THEN
                  CALL KERNEL_ICE2D
     &                (XI3,YI3,XJ,YJ,HXI,HYI,HXJ,HYJ,W,DWX,DWY,1)
                  KCNT=KCNT+1
                  CALL SETKRN_ICE2D
     &                (KCNT,M,W,DWX,DWY,7,PW,PDWX,PDWY,NXTP)
                  DIV=(UPXK3-UPXN)*(XI3-XJ)+(UPYK3-UPYN)*(YI3-YJ)
                  DIS2=(XI3-XJ)**2+(YI3-YJ)**2
                  XVISC=CALA*DIV/(DIS2+0.01*AVGH**2)
                  AVISC(KCNT)=0.0
                  IF(DIV.LT.0.0) AVISC(KCNT)=-XVISC
                  PUXNK=PM(K)*(UPXN-UPXK3)/UM0(M)
                  PUYNK=PM(K)*(UPYN-UPYK3)/UM0(M)
                  DUDX(M)=DUDX(M)+PUXNK*DWX
                  DUDY(M)=DUDY(M)+PUXNK*DWY
                  DVDX(M)=DVDX(M)+PUYNK*DWX
                  DVDY(M)=DVDY(M)+PUYNK*DWY
                  UM(M)=UM(M)+PM(K)*W
               ENDIF
            ENDIF

!C	M'S IMAGINE TO K

            IF (K.EQ.M) GO TO 400

            IF (KNN.NE.0) THEN
               S=PARDIS(KNN)
               XJ0=XJ-2.0*S*PAPHA2(KNN)
               YJ0=YJ+2.0*S*PAPHA1(KNN)
               VT=UPXN*PAPHA1(KNN)+UPYN*PAPHA2(KNN)
               VN=-(-UPXN*PAPHA2(KNN)+UPYN*PAPHA1(KNN))
               UPXN0=VT*PAPHA1(KNN)-VN*PAPHA2(KNN)
               UPYN0=VT*PAPHA2(KNN)+VN*PAPHA1(KNN)

               DIV=(UPXK-UPXN0)*(XI-XJ0)+(UPYK-UPYN0)*(YI-YJ0)
               DIS2=(XI-XJ0)**2+(YI-YJ0)**2
               XVISC=CALA*DIV/(DIS2+0.01*AVGH**2)
               DISIJX=ABS(XJ0-XI)
               DISIJY=ABS(YJ0-YI)
               IF (DISIJX.LE.DHX.AND.DISIJY.LE.DHY) THEN
                  CALL KERNEL_ICE2D
     &                (XI,YI,XJ0,YJ0,HXI,HYI,HXJ,HYJ,W,DWX,DWY,1)
                  PUXNK=PM(M)*(UPXN0-UPXK)/UM0(K)
                  PUYNK=PM(M)*(UPYN0-UPYK)/UM0(K)
                  KCNT=KCNT+1
                  CALL SETKRN_ICE2D
     &                 (KCNT,M,W,DWX,DWY,5,PW,PDWX,PDWY,NXTP)
                  AVISC(KCNT)=0.0
                  IF (DIV.LT.0.0) AVISC(KCNT)=-XVISC
                  DUDX(K)=DUDX(K)+PUXNK*DWX
                  DUDY(K)=DUDY(K)+PUXNK*DWY
                  DVDX(K)=DVDX(K)+PUYNK*DWX
                  DVDY(K)=DVDY(K)+PUYNK*DWY
                  UM(K)=UM(K)+PM(M)*W
               ENDIF
            ENDIF

            IF (KNNBM1.NE.0.AND.KBOOMN.EQ.-1) THEN
               S=PARDISBM(KNNBM1)
               XJ2=XJ-2.0*S*PAPHABM2(KNNBM1)
               YJ2=YJ+2.0*S*PAPHABM1(KNNBM1)
               VT=UPXN*PAPHABM1(KNNBM1)+UPYN*PAPHABM2(KNNBM1)
               VN=-(-UPXN*PAPHABM2(KNNBM1)+UPYN*PAPHABM1(KNNBM1))
               UPXN2=VT*PAPHABM1(KNNBM1)-VN*PAPHABM2(KNNBM1)
               UPYN2=VT*PAPHABM2(KNNBM1)+VN*PAPHABM1(KNNBM1)

               DIV=(UPXK-UPXN2)*(XI-XJ2)+(UPYK-UPYN2)*(YI-YJ2)
!                 (VI)KJ*RKJ
               DIS2=(XI-XJ2)**2+(YI-YJ2)**2
               XVISC=CALA*DIV/(DIS2+0.01*AVGH**2)
               DISIJX=ABS(XJ2-XI)
               DISIJY=ABS(YJ2-YI)
               IF (DISIJX.LE.DHX.AND.DISIJY.LE.DHY) THEN
                  CALL KERNEL_ICE2D
     &                (XI,YI,XJ2,YJ2,HXI,HYI,HXJ,HYJ,W,DWX,DWY,1)
                  PUXNK=PM(M)*(UPXN2-UPXK)/UM0(K)
                  PUYNK=PM(M)*(UPYN2-UPYK)/UM0(K)
                  KCNT=KCNT+1
                  CALL SETKRN_ICE2D
     &             (KCNT,M,W,DWX,DWY,6,PW,PDWX,PDWY,NXTP)
                  AVISC(KCNT)=0.0
                  IF (DIV.LT.0.0) AVISC(KCNT)=-XVISC
!                  ADD VISCOSITY FOR APPROACHING PARCELS
                  DUDX(K)=DUDX(K)+PUXNK*DWX
                  DUDY(K)=DUDY(K)+PUXNK*DWY
                  DVDX(K)=DVDX(K)+PUYNK*DWX
                  DVDY(K)=DVDY(K)+PUYNK*DWY
                  UM(K)=UM(K)+PM(M)*W
               ENDIF
            ENDIF

		         IF (KNNBM2.NE.0.AND.KBOOMN.EQ.-1) THEN
               S=PARDISBM(KNNBM2)
               XJ3=XJ-2.0*S*PAPHABM2(KNNBM2)
               YJ3=YJ+2.0*S*PAPHABM1(KNNBM2)
               VT=UPXN*PAPHABM1(KNNBM2)+UPYN*PAPHABM2(KNNBM2)
!               ICE VELOCITY DISTRIBUTED ON THE BOOM
               VN=-(-UPXN*PAPHABM2(KNNBM2)+UPYN*PAPHABM1(KNNBM2))
               UPXN3=VT*PAPHABM1(KNNBM2)-VN*PAPHABM2(KNNBM2)
!               ICE VELOCITY OF IMAGINERY PARCEL
               UPYN3=VT*PAPHABM2(KNNBM2)+VN*PAPHABM1(KNNBM2)

               DIV=(UPXK-UPXN3)*(XI-XJ3)+(UPYK-UPYN3)*(YI-YJ3)
!                 (VI)KJ*RKJ
               DIS2=(XI-XJ3)**2+(YI-YJ3)**2
!                 RKJ^2
               XVISC=CALA*DIV/(DIS2+0.01*AVGH**2)
               DISIJX=ABS(XJ3-XI)
               DISIJY=ABS(YJ3-YI)
               IF (DISIJX.LE.DHX.AND.DISIJY.LE.DHY) THEN
                  CALL KERNEL_ICE2D
     &                 (XI,YI,XJ3,YJ3,HXI,HYI,HXJ,HYJ,W,DWX,DWY,1)
                  PUXNK=PM(M)*(UPXN3-UPXK)/UM0(K)
                  PUYNK=PM(M)*(UPYN3-UPYK)/UM0(K)
                  KCNT=KCNT+1
                  CALL SETKRN_ICE2D
     &                (KCNT,M,W,DWX,DWY,8,PW,PDWX,PDWY,NXTP)
                  AVISC(KCNT)=0.0
                  IF (DIV.LT.0.0) AVISC(KCNT)=-XVISC
!                  ADD VISCOSITY FOR APPROACHING PARCELS
                  DUDX(K)=DUDX(K)+PUXNK*DWX
                  DUDY(K)=DUDY(K)+PUXNK*DWY
                  DVDX(K)=DVDX(K)+PUYNK*DWX
                  DVDY(K)=DVDY(K)+PUYNK*DWY
                  UM(K)=UM(K)+PM(M)*W
               ENDIF
            ENDIF
  400    CONTINUE

  300 CONTINUE

      DO 700 K = 1, KNP
         IF (UM(K).LE.0.) THEN
            WRITE(*,*)'UM(K)<=0,K,UM(K)=',K,UM(K)
          WRITE(*,*) 'PARCEL MASS DENSITY <=0! PROGRAM WILL BE STOPPED.'
            STOP
         ENDIF
!        C	IN DYNAMIC, SURFACE (SKIM) ICE AND FRAZIL ARE LUMPED TOGETHER.
!        C	MAXIMUM CONCENTRATION USE ANMAX.
         ANP(K) = UM(K)/(RHOICE*THI0P(K))
         ANEX = AMAX1(ANP(K)-ANMAX,0.0)
         THIP(K) = ANP(K)*THI0P(K)/(ANP(K)-ANEX)
         ANP(K) = ANP(K)-ANEX
!         CALL PHIANG_ICE2D(PHI,FDIV,FCOV)
         FDIV=(TAN(PI/4.-PHI/2.))**2
         FCOV=(TAN(PI/4.+PHI/2.))**2
         PR(K) = FCOV*(1.-ROI)*(RHOICE*GRAVT*THIP(K)/2.)*
     &      (ANP(K)/ANMAX)**PJ

          VE_KD = TAN(PI*0.25-PHI*0.5)**2
          VE_KC = TAN(PI*0.25+PHI*0.5)**2
          VE_K0 = 1.0 - SIN(PHI)
          VE_Q  = (ANP(K)/ANMAX)**PJ

          POISSON_NU = 0.3
          E  = 2.0
          E_0 = 1.0E+4

!        C		CALCULATE THE BULK AND SHEAR MODULI
!        C		IN THE TWO-DIMENSIONAL PLANE STRESS PROBLEM.
          VE_K = E_0/(2.0*(1.0 - POISSON_NU)) * VE_Q
          VE_G = E_0/(2.0*(1.0 + POISSON_NU)) * VE_Q
!        C	    /------------------------------------------------------------
!        C         FOR NORMAL FLOW RULE
          STRAIN_XX0 = DUDXT(K)
          STRAIN_YY0 = DVDYT(K)
          STRAIN_XY0 = DUDYDVDXT(K)

          D_STRAIN_XX0 = DUDX(K)*TMN
          D_STRAIN_YY0 = DVDY(K)*TMN
          D_STRAIN_XY0 = 0.5*(DUDY(K)+DVDX(K))*TMN

         STRESS_XX0 = SIGXX(K)
         STRESS_YY0 = SIGYY(K)
         STRESS_XY0 = SIGXY(K)

!        C	    MATRIX OF ELASTICITY
          D11 = VE_K + VE_G
          D12 = VE_K - VE_G
          D21 = D12
          D22 = D11
          D33 = 2.* VE_G

!        C         NORMAL OF YIELD CURVE
          DETERM = SQRT((STRESS_XX0 - STRESS_YY0)**2/4. + STRESS_XY0**2)
          DETERM=AMAX1(DETERM,0.000001)
          STRESS_I_X = 0.5+0.25*(STRESS_XX0-STRESS_YY0) / DETERM
          STRESS_I_Y = 0.5-0.25*(STRESS_XX0-STRESS_YY0) / DETERM
          STRESS_I_XY = STRESS_XY0 / DETERM

          STRESS_II_X = STRESS_I_Y
          STRESS_II_Y = STRESS_I_X
          STRESS_II_XY = -STRESS_I_XY
!        C         -----------------------------------------------------------/
!        C		STRAIN RATE:
          STRAIN_RATE_XX = DUDX(K)
          STRAIN_RATE_YY = DVDY(K)
          STRAIN_RATE_XY = 0.5*(DUDY(K)+DVDX(K))

          DUDXT(K) = DUDXT(K) + DUDX(K)*TMN
          DVDYT(K) = DVDYT(K) + DVDY(K)*TMN
          DUDYDVDXT(K) = DUDYDVDXT(K) + 0.5*(DUDY(K)+DVDX(K))*TMN

!        C		UPDATE THE STRAIN TENSOR
          STRAIN_XX = DUDXT(K)
          STRAIN_YY = DVDYT(K)
          STRAIN_XY = DUDYDVDXT(K)

!        C		ICE HYDROSTATIC PRESSURE
          HYDRO_PR = 0.5*(1.0-ROI)*RHOICE*GRAVT*THIP(K)*VE_Q
          HYDROPR(K) = HYDRO_PR
          VE_PR = VE_K0 * HYDRO_PR

1111		CONTINUE
!        C		KSTRESSSTATE(K) MEANS THE STRESS STATE: 0-ELASTIC;1-PLASTIC.
          IF(KSTRESSSTATE(K) .EQ. 0) THEN
           ZETA_0 = 1.0E6
           ZETA_0 = 0.0
          ELSE
           ZETA_0 = 0.0
          ENDIF

!        C		BULK AND SHEAR MODULI FOR VISCOUS LAW
          ZETA_VE=ZETA_0 * VE_Q
          ETA_VE=ZETA_0/(E*E) * VE_Q

!        C		(1) CALCULATE STRESS WITH VE CONSTITUTIVE MODEL;
          STRESS_XX = STRAIN_RATE_XX*(ZETA_VE+ETA_VE) - VE_PR +
     &                STRAIN_RATE_YY*(ZETA_VE-ETA_VE) +
     &                STRAIN_XX*(VE_K+VE_G) + STRAIN_YY*(VE_K-VE_G)

          STRESS_YY = STRAIN_RATE_YY*(ZETA_VE+ETA_VE) - VE_PR +
     &                STRAIN_RATE_XX*(ZETA_VE-ETA_VE) +
     &                STRAIN_YY*(VE_K+VE_G) + STRAIN_XX*(VE_K-VE_G)

          STRESS_XY = 2.0*STRAIN_RATE_XY*ETA_VE + 2.0*STRAIN_XY * VE_G

!        C		(2)  CALCULATE PRINCIPLE STRESSES;
          STRESS_A = (STRESS_XX + STRESS_YY)/2.0
          STRESS_B = (STRESS_XX - STRESS_YY)/2.0

          STRESS_I =STRESS_A+SQRT(STRESS_B*STRESS_B+STRESS_XY*STRESS_XY)
          STRESS_II=STRESS_A-SQRT(STRESS_B*STRESS_B+STRESS_XY*STRESS_XY)

!        C		(3)  CALCULATE FAILURE CURVE WITH PRINCIPLE STRESSES-- (1)

!        C		F_D: DIVERGENT YIELDING, F_C: CONVERGENT YIELDING, F_S:	SHEAR YIELDING:
          F_C = -HYDRO_PR - VE_KD*STRESS_II
          F_D =  STRESS_I + VE_KD*HYDRO_PR
          F_S =  STRESS_I - VE_KD*STRESS_II

          ELATA = 0.0001
          IF(F_D.GT.ELATA .OR. F_C.GT.ELATA .OR. F_S.GT.ELATA) THEN
           IF(KSTRESSSTATE(K) .EQ. 0) THEN
            KSTRESSSTATE(K) = 1
            GO TO 1111
           ENDIF
          ELSE
           KSTRESSSTATE(K) = 0
          ENDIF

          F_A = STRESS_I + HYDRO_PR
          F_B = STRESS_II+ VE_KD*STRESS_I + HYDRO_PR*(VE_KC+VE_KD)
          F_E = STRESS_II+ VE_KD*STRESS_I + HYDRO_PR*(1.0+VE_KD**2)
          F_F = STRESS_II+ HYDRO_PR

          IF( ABS(STRESS_XX-STRESS_YY) .LT. 0.00001)THEN
           IF(STRESS_XY .LT. -0.00001) THEN
            ANGLESTR = PI*0.25
           ELSEIF(STRESS_XY .GT. 0.00001) THEN
            ANGLESTR = PI*0.75
           ELSE
            ANGLESTR = PI*0.5
           ENDIF
          ELSE
           ANGLESTR = 0.5*ATAN(-2.0*STRESS_XY/(STRESS_XX-STRESS_YY))
           IF( STRESS_XX .LT. STRESS_YY) THEN
            ANGLESTR = ANGLESTR + PI*0.5
           ELSEIF( STRESS_XX.GT.STRESS_YY .AND. STRESS_XY.GT.0.0)THEN
            ANGLESTR = ANGLESTR + PI
           ENDIF
          ENDIF

!        C	    (4)  JUDGE ICE YEILDING:
!        C		NO:  F < 0,  CALCULATE INTERNAL ICE FORCE WITH VE EQUATION.
!        C		YES: F >= 0, CALCULATE INTERNAL ICE FORCE WITH VP EQUATIONS.

          IF(F_D.GT.ELATA .OR. F_C.GT.ELATA .OR. F_S.GT.ELATA) THEN
           KSTRESSSTATE(K) = 1
           NCASE=0
!        C			CASE (1)+(2):
           IF(F_C.GE.-ELATA .AND. F_A.LE.ELATA) THEN
            STRESS_1 = STRESS_I
            STRESS_2 = -VE_KC*HYDRO_PR
            IF(STRESS_1 .LT. (-VE_KC*HYDRO_PR) ) THEN
             STRESS_1 = -VE_KC*HYDRO_PR
            ELSE
!        C             CASE (2) FLOW RULE
            NCASE=2
            D1 = D11 * D_STRAIN_XX0 + D12 * D_STRAIN_YY0
            D2 = D21 * D_STRAIN_XX0 + D22 * D_STRAIN_YY0
            D3 = D33 * D_STRAIN_XY0

            DFDX = STRESS_II_X
            DFDY = STRESS_II_Y
            DFDXY = STRESS_II_XY

            TOP = DFDX * D1 + DFDY * D2 + DFDXY * D3

            D1 = D11 * DFDX + D12 * DFDY
            D2 = D21 * DFDX + D22 * DFDY
            D3 = D33 * DFDXY
            BOTTOM = DFDX * D1 + DFDY * D2 + DFDXY * D3
            BOTTOM = AMAX1(BOTTOM,0.000001)

            DLAMDA = TOP/BOTTOM

            DSTRESS_XX = D11 * (D_STRAIN_XX0 - DLAMDA * DFDX) +
     &                          D12 * (D_STRAIN_YY0 - DLAMDA * DFDY)
            DSTRESS_YY = D21 * (D_STRAIN_XX0 - DLAMDA * DFDX) +
     &                          D22 * (D_STRAIN_YY0 - DLAMDA * DFDY)
            DSTRESS_XY = D33 * (D_STRAIN_XY0 - DLAMDA * DFDXY)

            STRESS_XX = STRESS_XX0 + DSTRESS_XX
            STRESS_YY = STRESS_YY0 + DSTRESS_YY
            STRESS_XY = STRESS_XY0 + DSTRESS_XY
            END IF
!        C			CASE (3):
           ELSE IF(F_A.GE.-ELATA .AND. F_B.LE.ELATA) THEN
            STRESS_1 = -HYDRO_PR
            STRESS_2 = -VE_KC*HYDRO_PR
!        C			CASE (4):
           ELSE IF(F_S.GE.-ELATA .AND. F_B.GE.-ELATA .AND.
     &             F_E.LE.ELATA) THEN
            STRESS_1 = (STRESS_I+VE_KC*STRESS_II)/(1.0+VE_KC**2)
            STRESS_2 = VE_KC*STRESS_1
!        C             CASE (4) FLOW RULE
            NCASE = 4
            D1 = D11 * D_STRAIN_XX0 + D12 * D_STRAIN_YY0
            D2 = D21 * D_STRAIN_XX0 + D22 * D_STRAIN_YY0
            D3 = D33 * D_STRAIN_XY0

            DFDX = STRESS_I_X - VE_KD * STRESS_II_X
            DFDY = STRESS_I_Y - VE_KD * STRESS_II_Y
            DFDXY = STRESS_I_XY - VE_KD * STRESS_II_XY

            TOP = DFDX * D1 + DFDY * D2 + DFDXY * D3

            D1 = D11 * DFDX + D12 * DFDY
            D2 = D21 * DFDX + D22 * DFDY
            D3 = D33 * DFDXY
            BOTTOM = DFDX * D1 + DFDY * D2 + DFDXY * D3
            BOTTOM = AMAX1(BOTTOM,0.000001)
            DLAMDA = TOP/BOTTOM

            DSTRESS_XX = D11 * (D_STRAIN_XX0 - DLAMDA * DFDX) +
     &                     D12 * (D_STRAIN_YY0 - DLAMDA * DFDY)
            DSTRESS_YY = D21 * (D_STRAIN_XX0 - DLAMDA * DFDX) +
     &                     D22 * (D_STRAIN_YY0 - DLAMDA * DFDY)
            DSTRESS_XY = D33 * (D_STRAIN_XY0 - DLAMDA * DFDXY)

            STRESS_XX = STRESS_XX0 + DSTRESS_XX
            STRESS_YY = STRESS_YY0 + DSTRESS_YY
            STRESS_XY = STRESS_XY0 + DSTRESS_XY

!        C			CASE (5):
           ELSE IF(F_E.GE.-ELATA .AND. F_F.LE.ELATA) THEN
            STRESS_1 = -VE_KD*HYDRO_PR
            STRESS_2 = -HYDRO_PR
!        C			CASE (6)+(7):
           ELSE IF(F_D.GE.-ELATA .AND. F_F.GE.-ELATA) THEN
            STRESS_1 = -VE_KD*HYDRO_PR
            STRESS_2 = STRESS_II
            IF (STRESS_2 .GT. (-VE_KD*HYDRO_PR) ) THEN
             STRESS_2 = -VE_KD*HYDRO_PR
            ELSE
!        C             CASE (6) FLOW RULE
            NCASE = 6
            D1 = D11 * D_STRAIN_XX0 + D12 * D_STRAIN_YY0
            D2 = D21 * D_STRAIN_XX0 + D22 * D_STRAIN_YY0
            D3 = D33 * D_STRAIN_XY0

            DFDX = STRESS_I_X
            DFDY = STRESS_I_Y
            DFDXY = STRESS_I_XY

            TOP = DFDX * D1 + DFDY * D2 + DFDXY * D3

            D1 = D11 * DFDX + D12 * DFDY
            D2 = D21 * DFDX + D22 * DFDY
            D3 = D33 * DFDXY
            BOTTOM = DFDX * D1 + DFDY * D2 + DFDXY * D3
            BOTTOM = AMAX1(BOTTOM,0.000001)
            DLAMDA = TOP/BOTTOM

            DSTRESS_XX = D11 * (D_STRAIN_XX0 - DLAMDA * DFDX) +
     &                     D12 * (D_STRAIN_YY0 - DLAMDA * DFDY)
            DSTRESS_YY = D21 * (D_STRAIN_XX0 - DLAMDA * DFDX) +
     &                     D22 * (D_STRAIN_YY0 - DLAMDA * DFDY)
            DSTRESS_XY = D33 * (D_STRAIN_XY0 - DLAMDA * DFDXY)

            STRESS_XX = STRESS_XX0 + DSTRESS_XX
            STRESS_YY = STRESS_YY0 + DSTRESS_YY
            STRESS_XY = STRESS_XY0 + DSTRESS_XY
            ENDIF
           ELSE
            STRESS_1 = -HYDRO_PR
            STRESS_2 = -HYDRO_PR
            WRITE(*,'(8G12.4)')K,THIP(K),ANP(K),PM(K),HPX(K),SIGXX(K)
            WRITE(*,*)'STRESS_I =', STRESS_I
            WRITE(*,*)'STRESS_II=', STRESS_II
            WRITE(*,*)'HYDRO_PR =', HYDRO_PR
            WRITE(*,*)'F_C      =', F_C
            WRITE(*,*)'F_S      =', F_S
            WRITE(*,*)'F_D      =', F_D
            WRITE(*,*)'F_A      =', F_A
            WRITE(*,*)'F_B      =', F_B
            WRITE(*,*)'F_E      =', F_E
            WRITE(*,*)'F_F      =', F_F
            STOP
           ENDIF

           IF ( NCASE.EQ.0) THEN
!                        ONLY FOR CORNER REGIONS OF THE YIELD CURVES
              STRESS_XX = 0.5*(STRESS_1+STRESS_2)
     &                    +0.5*(STRESS_1-STRESS_2)*COS(2.0*ANGLESTR)
              STRESS_YY = 0.5*(STRESS_1+STRESS_2)
     &                    -0.5*(STRESS_1-STRESS_2)*COS(2.0*ANGLESTR)
              STRESS_XY =-0.5*(STRESS_1-STRESS_2)*SIN(2.0*ANGLESTR)
           END IF
!C			------------END OF PLASTIC STRESS CALCULATION.
!C			CALCULATING THE STRAIN FROM THE YIELDING CURVE:
           VE_A = STRESS_XX - STRAIN_RATE_XX * (ZETA_VE + ETA_VE)
     &          - STRAIN_RATE_YY * (ZETA_VE - ETA_VE) + VE_PR
                VE_B = STRESS_YY - STRAIN_RATE_YY*(ZETA_VE+ETA_VE)
     &          - STRAIN_RATE_XX*(ZETA_VE-ETA_VE) + VE_PR

           STRAIN_XX = ((VE_K+VE_G)*VE_A - (VE_K-VE_G)*VE_B)/
     &                  (4.0*VE_K*VE_G)
           STRAIN_YY = ((VE_K+VE_G)*VE_B - (VE_K-VE_G)*VE_A)/
     &                 (4.0*VE_K*VE_G)
           STRAIN_XY=(STRESS_XY-2.0*STRAIN_RATE_XY*ETA_VE)/(2.0*VE_G)

          ENDIF

          DUDXT(K) = STRAIN_XX
          DVDYT(K) = STRAIN_YY
          DUDYDVDXT(K) = STRAIN_XY

          SIGXX(K) = STRESS_XX
          SIGYY(K) = STRESS_YY
          SIGXY(K) = STRESS_XY

!		-------END OF VEP MODEL BY JI.-------
!CHECK TIME STEP
         IF (JOBON.EQ.0) THEN
            VIC(K)=SQRT((PJ+2.)*PR(K)/RHOICE)
            VIC(K)=SQRT((PJ+0.)*PR(K)/RHOICE)
            TPCX1=CBETA*HPX(K)/(ABS(UPX(K))+VIC(K))
            TPCY1=CBETA*HPY(K)/(ABS(UPY(K))+VIC(K))
            TPCX2=CBETA*SQRT(HPX(K)/AMAX1(ABS(STRFX(K)/UM(K)),VSM))
            TPCY2=CBETA*SQRT(HPY(K)/AMAX1(ABS(STRFY(K)/UM(K)),VSM))
            TPC=AMIN1(TPCX1,TPCY1,TPCX2,TPCY2,DELTATI)
            RNC=0.0
            IF (TPC.LT.DELTATI)
     &         RNC=AINT(DLOG(DELTATI/TPC)/DLOG(2.D0))+1.0
            RNC=AMIN1(2.0**RNC,RNCMX)
            TP(K)=DELTATI/RNC
            TPG(K)=TIMICE+TP(K)
            MNC=MAX0(INT(RNC),MNC)
         ENDIF
  700 CONTINUE

      RETURN
      END SUBROUTINE DENSITY1_ICE2D

