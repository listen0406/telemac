!                    *****************
                  SUBROUTINE PARCELSHIFT_ICE2D
!                    *****************
!
     &(XP,YP,XP0,YP0,KNP,UPX,UPY,UPX0,UPY0,UM,PM,IDELTA,IPBOOM,NAPHABM,
     & NAPHA)

      USE DECLARATIONS_KHIONE,ONLY: PAPHA1,PAPHA2,PARDIS,PAPHABM1,
     &                              PAPHABM2,PARDISBM,TMN
      IMPLICIT NONE
      INTEGER, INTENT(IN) :: KNP
      INTEGER, INTENT(IN) :: IDELTA(KNP),IPBOOM(KNP),NAPHABM(KNP,2),
     &                       NAPHA(KNP)
      DOUBLE PRECISION, INTENT(IN) :: XP0(KNP),YP0(KNP),PM(KNP),
     &                                UPX0(KNP),UPY0(KNP),UM(KNP)
      DOUBLE PRECISION, INTENT(INOUT) :: XP(KNP),YP(KNP),UPX(KNP),
     &                                   UPY(KNP)
      DOUBLE PRECISION:: S,SBM,RAD,ALPHA1,ALPHA2,VIT,VIN
      INTEGER K,KN,KNNBM1,KNNBM2

      DO 300 K = 1, KNP
        IF(XP(K).EQ.-100000.0) GO TO 300
        XP(K)=XP0(K)+0.5*(UPX(K)+UPX0(K))*TMN
        YP(K)=YP0(K)+0.5*(UPY(K)+UPY0(K))*TMN
!        WRITE(*,'(A8,10G12.7)') 'SHIFT',XP0(K),YP0(K),XP(K),YP(K)
  300 CONTINUE

!	ICE PARCEL IS LIMITED TO REACH LAND AND BOOM BOUNDARY
      DO 699 K=1, KNP
         IF (IDELTA(K).EQ.2) GO TO 699
         KN=NAPHA(K)
         IF (KN.NE.0) THEN
            S=PARDIS(KN)
            RAD=SQRT(PM(K)/UM(K))*0.45
            IF (S.LT.RAD) THEN
               ALPHA1=PAPHA1(KN)
               ALPHA2=PAPHA2(KN)
               VIT=UPX(K)*ALPHA1+UPY(K)*ALPHA2
               VIN=-UPX(K)*ALPHA2+UPY(K)*ALPHA1
               IF(VIN.GT.0)VIN=0
               UPX(K) = VIT*ALPHA1-VIN*ALPHA2
               UPY(K) = VIT*ALPHA2+VIN*ALPHA1
               XP(K)=XP0(K)+ UPX(K)*TMN
               YP(K)=YP0(K)+ UPY(K)*TMN
            END IF
         END IF

         IF ( IPBOOM(K).EQ.-1) THEN
            KNNBM1=NAPHABM(K,1)
            IF (KNNBM1.NE.0) THEN
               SBM=PARDISBM(KNNBM1)
               RAD=SQRT(PM(K)/UM(K))*0.45
               IF (SBM.LT.RAD) THEN
                  ALPHA1=PAPHABM1(KNNBM1)
                  ALPHA2=PAPHABM2(KNNBM1)
                  VIT=UPX(K)*ALPHA1+UPY(K)*ALPHA2
                  VIN=-UPX(K)*ALPHA2+UPY(K)*ALPHA1
                  IF (VIN.GT.0)VIN=0
                  UPX(K) = VIT*ALPHA1-VIN*ALPHA2
                  UPY(K) = VIT*ALPHA2+VIN*ALPHA1
                  XP(K)=XP0(K)+ UPX(K)*TMN
                  YP(K)=YP0(K)+ UPY(K)*TMN
               ENDIF
            ENDIF
            KNNBM2=NAPHABM(K,2)
            IF (KNNBM2.NE.0) THEN
               SBM=PARDISBM(KNNBM2)
               RAD=SQRT(PM(K)/UM(K))*0.45
               IF (SBM.LT.RAD) THEN
                  ALPHA1=PAPHABM1(KNNBM2)
                  ALPHA2=PAPHABM2(KNNBM2)
                  VIT=UPX(K)*ALPHA1+UPY(K)*ALPHA2
                  VIN=-UPX(K)*ALPHA2+UPY(K)*ALPHA1
                  IF (VIN.GT.0)VIN=0
                  UPX(K) = VIT*ALPHA1-VIN*ALPHA2
                  UPY(K) = VIT*ALPHA2+VIN*ALPHA1
                  XP(K)=XP0(K)+ UPX(K)*TMN
                  YP(K)=YP0(K)+ UPY(K)*TMN
               ENDIF
            ENDIF
         END IF
  699 CONTINUE

      RETURN
      END SUBROUTINE PARCELSHIFT_ICE2D
