!------------------------------------------------------------------------------------------
!                    *****************
                  SUBROUTINE DENSITY0_ICE2D
!                    *****************
!
     &(KNP,UM,NSORT,XP,YP,HPX,HPY,NAPHA,NAPHABM,IPBOOM,PAPHA1,PAPHA2,
     & PARDIS,PAPHABM1,PAPHABM2,PARDISBM,MAXNBP,PM,ANP,THI0P,THIP)

      USE DECLARATIONS_KHIONE,ONLY:HPI0,RHOICE,ANMAX,NBM,XBM,YBM
      IMPLICIT NONE
      INTEGER, INTENT(IN) ::KNP,NAPHA(KNP),NAPHABM(KNP,2),IPBOOM(KNP),
     &                      NSORT(KNP),MAXNBP
      DOUBLE PRECISION, INTENT(IN) :: PAPHA1(MAXNBP),PAPHA2(MAXNBP),
     &                                PARDIS(MAXNBP),PAPHABM1(MAXNBP),
     &                                PAPHABM2(MAXNBP),PARDISBM(MAXNBP),
     &                                PM(KNP),HPX(KNP),HPY(KNP),
     &                                XP(KNP),YP(KNP),THI0P(KNP)
      DOUBLE PRECISION, INTENT(OUT) :: UM(KNP),THIP(KNP)
      DOUBLE PRECISION, INTENT(OUT) :: ANP(KNP)
      INTEGER I,J,K,M,KCNT,KN,KNBM_1,KNBM_2,KBOOM,KNN,KNNBM1,KNNBM2,
     &        KBOOMN,I1,ICROSS
      DOUBLE PRECISION :: DHX,DHY,XI,YI,HXI,HYI,XI3,YI3,XJ3,YJ3,S,XI0,
     &                    YI0,XI2,YI2,XJ,YJ,DX,DY,HXJ,HYJ,AVGH,CFH,XJ0,
     &                    YJ0,XJ2,YJ2,X3,Y3,X4,Y4,DOTP,DWX,DWY,W,
     &                    DISIJX,DISIJY,ANEX

      CFH = 2.5
      DO 10 K = 1, KNP
         UM(K)=0.0
   10 CONTINUE

!	UPDATE PARCEL DENSITY AND VELOCITY GRADIENT

      KCNT=0
      DO 300 I=1,KNP
         K=NSORT(I)
         DHX=CFH*HPI0
         DHY=DHX
         XI=XP(K)
         YI=YP(K)
         HXI=HPX(K)
         HYI=HPY(K)

         KN=NAPHA(K)
         KNBM_1=NAPHABM(K,1)
         KNBM_2=NAPHABM(K,2)
         KBOOM=IPBOOM(K)
         XI3=0.0;YI3=0;XJ3=0.0;YJ3=0;

!	FIND K' (IMAGE OF PARCEL K)

         IF (KN.NE.0) THEN
            S=PARDIS(KN)
            XI0=XI-2.0*S*PAPHA2(KN)
            YI0=YI+2.0*S*PAPHA1(KN)
         ENDIF
         IF (KNBM_1.NE.0.AND.KBOOM.EQ.-1) THEN
            S=PARDISBM(KNBM_1)
            XI2=XI-2.0*S*PAPHABM2(KNBM_1)
            YI2=YI+2.0*S*PAPHABM1(KNBM_1)
         ENDIF
         IF (KNBM_2.NE.0.AND.KBOOM.EQ.-1) THEN
            S=PARDISBM(KNBM_2)
            XI3=XI-2.0*S*PAPHABM2(KNBM_2)
            YI3=YI+2.0*S*PAPHABM1(KNBM_2)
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
            AVGH=AMIN1(0.5*(HXI+HXJ),0.5*(HYI+HYJ))
            KNN=NAPHA(M)
            KNNBM1=NAPHABM(M,1)
            KNNBM2=NAPHABM(M,2)
            KBOOMN=IPBOOM(M)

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

            CALL KERNEL_ICE2D(XI,YI,XJ,YJ,HXI,HYI,HXJ,HYJ,W,DWX,DWY,1)

!	M TO K
            UM(K)=UM(K)+PM(M)*W

!C	K TO M
            IF (M.NE.K) THEN
               UM(M)=UM(M)+PM(K)*W
            END IF

!	K'S IMAGINE TO M
            IF (KN.NE.0) THEN
               DISIJX=ABS(XI0-XJ)
               DISIJY=ABS(YI0-YJ)
               IF (DISIJX.LE.DHX.AND.DISIJY.LE.DHY) THEN
                  CALL KERNEL_ICE2D
     &                (XI0,YI0,XJ,YJ,HXI,HYI,HXJ,HYJ,W,DWX,DWY,1)
                  UM(M)=UM(M)+PM(K)*W
               ENDIF
            ENDIF

            IF (KNBM_1.NE.0.AND.KBOOM.EQ.-1) THEN
               DISIJX=ABS(XI2-XJ)
               DISIJY=ABS(YI2-YJ)
               IF (DISIJX.LE.DHX.AND.DISIJY.LE.DHY) THEN
                  CALL KERNEL_ICE2D
     &                 (XI2,YI2,XJ,YJ,HXI,HYI,HXJ,HYJ,W,DWX,DWY,1)
                  UM(M)=UM(M)+PM(K)*W
               ENDIF
            ENDIF

            IF (KNBM_2.NE.0.AND.KBOOM.EQ.-1) THEN
               DISIJX=ABS(XI3-XJ)
               DISIJY=ABS(YI3-YJ)
               IF (DISIJX.LE.DHX.AND.DISIJY.LE.DHY) THEN
                  CALL KERNEL_ICE2D
     &                 (XI3,YI3,XJ,YJ,HXI,HYI,HXJ,HYJ,W,DWX,DWY,1)
                  UM(M)=UM(M)+PM(K)*W
               ENDIF
            ENDIF

!	M'S IMAGINE TO K
            IF (K.EQ.M) GO TO 400

            IF (KNN.NE.0) THEN
               S=PARDIS(KNN)
               XJ0=XJ-2.0*S*PAPHA2(KNN)
               YJ0=YJ+2.0*S*PAPHA1(KNN)

               DISIJX=ABS(XJ0-XI)
               DISIJY=ABS(YJ0-YI)
               IF (DISIJX.LE.DHX.AND.DISIJY.LE.DHY) THEN
                  CALL KERNEL_ICE2D
     &                (XI,YI,XJ0,YJ0,HXI,HYI,HXJ,HYJ,W,DWX,DWY,1)
                  UM(K)=UM(K)+PM(M)*W
               ENDIF
            ENDIF

            IF (KNNBM1.NE.0.AND.KBOOMN.EQ.-1) THEN
               S=PARDISBM(KNNBM1)
               XJ2=XJ-2.0*S*PAPHABM2(KNNBM1)
               YJ2=YJ+2.0*S*PAPHABM1(KNNBM1)
               DISIJX=ABS(XJ2-XI)
               DISIJY=ABS(YJ2-YI)
               IF (DISIJX.LE.DHX.AND.DISIJY.LE.DHY) THEN
                  CALL KERNEL_ICE2D
     &                 (XI,YI,XJ2,YJ2,HXI,HYI,HXJ,HYJ,W,DWX,DWY,1)
                  UM(K)=UM(K)+PM(M)*W
               ENDIF
            ENDIF

            IF (KNNBM2.NE.0.AND.KBOOMN.EQ.-1) THEN
               S=PARDISBM(KNNBM2)
               XJ3=XJ-2.0*S*PAPHABM2(KNNBM2)
               YJ3=YJ+2.0*S*PAPHABM1(KNNBM2)
               DISIJX=ABS(XJ3-XI)
               DISIJY=ABS(YJ3-YI)
               IF (DISIJX.LE.DHX.AND.DISIJY.LE.DHY) THEN
                  CALL KERNEL_ICE2D
     &                (XI,YI,XJ3,YJ3,HXI,HYI,HXJ,HYJ,W,DWX,DWY,1)
                  UM(K)=UM(K)+PM(M)*W
               ENDIF
            ENDIF
  400    CONTINUE
  300 CONTINUE

      DO 700 K = 1, KNP
         IF (UM(K).LE.0.) THEN
            WRITE(*,*)'UM(K)<=0,K,UM(K)=',K,UM(K)
          WRITE(*,*) 'PARCEL MASS DENSITY <=0. PROGRAM WILL BE STOPPED.'
            STOP
         ENDIF
!	IN DYNAMIC, SURFACE (SKIM) ICE AND FRAZIL ARE LUMPED TOGETHER.
!	MAXIMUM CONCENTRATION USE ANMAX.
         ANP(K) = UM(K)/(RHOICE*THI0P(K))
         ANEX = AMAX1(ANP(K)-ANMAX,0.0)
         THIP(K) = ANP(K)*THI0P(K)/(ANP(K)-ANEX)
         ANP(K) = ANP(K)-ANEX
  700 CONTINUE

      RETURN
      END SUBROUTINE DENSITY0_ICE2D
