!                    *****************
                  SUBROUTINE PARVEL_ICE2D
!                    *****************
!
     &(XP,YP,XP0,YP0,KNP,UPX,UPY,UPX0,UPY0,UM,PM,IDELTA,IPBOOM,NAPHABM,
     & NAPHA,UPXW,UPYW,HHPK,NPOUT,NELEM,NODE1,NODE2,NODE3,WINDX,WINDY,
     & NPOIN,ANP,THIP,U,V,H,AIRE,NPARELM,NECODE,SIGXX,SIGYY,SIGXY
     & ,STRFX,STRFY,JSPAN,BMBUOY,BMFRIC,NBMSP,CHESTR,ZF,DETAX,DETAY,
     & THIFEM,HUN)

      USE DECLARATIONS_RICE2D,ONLY: PAPHA1,PAPHA2,PARDIS,PAPHABM1,KDPR,
     &                              PAPHABM2,PARDISBM,TMN,ROI,GRAVT,THI0
     &                              ,FRIC1,FRIC2,STPV,WDCA,RHOICE,RHOW,
     &                              CNI,CNIMAX,XGMIN,YGMIN,IERR,TIMICE
!      USE DECLARATIONS_TELEMAC2D,ONLY :MESH
      IMPLICIT NONE
      INTEGER, INTENT(IN) :: KNP,NPOIN,NELEM,NBMSP,JSPAN(K)
      INTEGER, INTENT(IN) :: IPBOOM(KNP),NAPHABM(KNP,2),
     &                       NAPHA(KNP),NODE1(NELEM),NODE2(NELEM),
     &                       NODE3(NELEM),NPARELM(KNP),NECODE(NELEM)
      INTEGER, INTENT(INOUT) :: IDELTA(KNP),NPOUT(KNP)
      DOUBLE PRECISION, INTENT(IN) :: YP0(KNP),PM(KNP),
     &                                UM(KNP),
     &                                U(NPOIN),V(NPOIN),H(NPOIN),
     &                                AIRE(NELEM),ANP(KNP),
     &                                THIP(KNP),WINDX(NPOIN),
     &                                WINDY(NPOIN),STRFX(KNP),STRFY(KNP)
     &                                ,SIGXX(KNP),SIGYY(KNP),SIGXY(KNP),
     &                                BMBUOY(NBMSP),BMFRIC(NBMSP),
     &                                CHESTR(NPOIN),ZF(NPOIN),
     &                                DETAX(NPOIN),DETAY(NPOIN),
     &                                THIFEM(NPOIN),HUN(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: XP(KNP),YP(KNP),UPX(KNP),
     &                                   UPY(KNP),UPX0(KNP),UPY0(KNP),
     &                                   XP0(KNP),UPXW(KNP),
     &                                   UPYW(KNP),HHPK(KNP)
      DOUBLE PRECISION:: XT,YT,AV,AVP,HHP,VWXP,VWYP,S,SBM,HFRIC,CFBY,
     &                   CFBD,VIT0,VIN0,VWT,VWN,STFXTP,STFYTP,STRFT,
     &                   STRFN,ALPHA1,ALPHA2,WNDFT,WNDFN,WNDX,WNDY,
     &                   DHXP,DHYP,GRVFT,GRVFN,FT,FN,ANTH,SIGXXT,SIGYYT,
     &                   SIGXYT,SIGNK,BBB,FRN,SIGNKT,HHP1,WT,FB,
     &                   FRIC3,ZICEP,ZWIP,CNIP,CNIBP,APPK,COEF,CWP,
     &                   PUM,HTHIGH,SBM1,SBM2,PARSIZ,
     &                   VIN,VIT,ZWATP,VSM,CNB
      INTEGER K,KN,KNBM_1,KNBM_2,ICHKBY,ICHKBD,NIE,NTT,K1,K2,K3,NELM
      LOGICAL FLAG

      HTHIGH = 1.0E-4
      VSM = 1.0E-10

      DO 600 K=1, KNP
        ALPHA1 = 0.0
        ALPHA2 = 0.0

         AV=SQRT(UPX(K)**2+UPY(K)**2)

         XT=XP0(K)
         YT=YP0(K)

         NELM=NPARELM(K)
         IF (NELM.GT.0)THEN
            FLAG = .TRUE.
            CALL HYDROINTERP_ICE2D
     &          (XT,YT,VWXP,VWYP,HHP,HHP1,DHXP,DHYP,NELM,FLAG,NELEM,
     &           AIRE,NPOIN,H,U,V,DETAX,DETAY,THIFEM,HUN)
            NIE=NECODE(NELM)

            IF (FLAG) THEN
              NTT = 1
            ELSE
              NTT = -1
            END IF
         ELSE
            NTT=-1
         ENDIF

!	TAKE OUT PARCEL IN FIXED ICE ISLAND OR OUTSIDE DOMAIN

           IF (NIE.EQ.-3.OR.NTT.EQ.-1) THEN
              WRITE(IERR,*)'PARCEL OUTSIDE DOMAIN'
              WRITE(IERR,*)'K,XP,YP,TIMICE'
              WRITE(IERR,'(I8,F12.5)')K,XP(K)+XGMIN,YP(K)+YGMIN,
     &                                 TIMICE/3600.0
              WRITE(IERR,*)'K,NIE,NTT',K,NIE,NTT
              UPX(K)=0.0
              UPY(K)=0.0
              XP0(K)=-100000.0
              XP(K)=-100000.0
              GOTO 600
           ENDIF

         HHP=AMAX1(HHP,HTHIGH)
         HHPK(K)=HHP
         UPXW(K)=VWXP
         UPYW(K)=VWYP

!	AT INFLOW/OUTFLOW GRIDS
         IF (NIE.EQ.3) THEN
              NPOUT(K)=3
         ELSE IF (NIE.EQ.4) THEN
              NPOUT(K)=4
         ELSE
              NPOUT(K)=0
         END IF
!        WRITE(*,'(A5,10G12.4)') 'FLOW',NPOUT(K),VWXP,VWYP,HHP,HHP1,DHXP,
!     &                          DHYP,NELM

         K1=NODE1(NELM)
         K2=NODE2(NELM)
         K3=NODE3(NELM)

         IF (IDELTA(K).EQ.2) THEN
               UPX(K)=0
               UPY(K)=0
               UPX0(K)=0
               UPY0(K)=0
               GO TO 600
         ENDIF

         KN=NAPHA(K)
         KNBM_1=NAPHABM(K,1)
         KNBM_2=NAPHABM(K,2)
         S=999999.
         SBM=999999.
         HFRIC=SQRT(PM(K)/UM(K))*0.8

         IF (KN.NE.0) THEN
            S=PARDIS(KN)
         END IF
         IF (KNBM_1.NE.0) THEN
            SBM1=PARDISBM(KNBM_1)
         END IF
         IF (KNBM_2.NE.0) THEN
            SBM2=PARDISBM(KNBM_2)
         END IF
         CFBY=0.0
         CFBD=0.0
         ICHKBY=0
         ICHKBD=0
         VIT0=UPX0(K)
         VIN0=UPY0(K)
         VWT=VWXP
         VWN=VWYP

         STFXTP=STRFX(K)
         STFYTP=STRFY(K)
         STRFT=STFXTP
         STRFN=STFYTP
!     	GLOBAL => LOCAL
         IF (KNBM_1.NE.0.AND.SBM1.LT.HFRIC.AND.IPBOOM(K).EQ.(-1)) THEN
            ALPHA1=PAPHABM1(KNBM_1)
            ALPHA2=PAPHABM2(KNBM_1)
            VIT0=UPX0(K)*ALPHA1+UPY0(K)*ALPHA2
            VIN0=-UPX0(K)*ALPHA2+UPY0(K)*ALPHA1
            VWT= VWXP*ALPHA1+VWYP*ALPHA2
            VWN=-VWXP*ALPHA2+VWYP*ALPHA1
            STRFT= STFXTP*ALPHA1+STFYTP*ALPHA2
            STRFN=-STFXTP*ALPHA2+STFYTP*ALPHA1
            CFBY=FRIC2
            ICHKBY=1
         ENDIF

         IF (KNBM_2.NE.0.AND.SBM2.LT.HFRIC.AND.IPBOOM(K).EQ.(-1)) THEN
            ALPHA1=PAPHABM1(KNBM_2)
            ALPHA2=PAPHABM2(KNBM_2)
            VIT0=UPX0(K)*ALPHA1+UPY0(K)*ALPHA2
            VIN0=-UPX0(K)*ALPHA2+UPY0(K)*ALPHA1
            VWT= VWXP*ALPHA1+VWYP*ALPHA2
            VWN=-VWXP*ALPHA2+VWYP*ALPHA1
            STRFT= STFXTP*ALPHA1+STFYTP*ALPHA2
            STRFN=-STFXTP*ALPHA2+STFYTP*ALPHA1
            CFBY=FRIC1
            ICHKBY=1
         ENDIF

        IF (KN.NE.0.AND.S.LT.HFRIC) THEN
            ALPHA1=PAPHA1(KN)
            ALPHA2=PAPHA2(KN)
            VIT0=UPX0(K)*ALPHA1+UPY0(K)*ALPHA2
            VIN0=-UPX0(K)*ALPHA2+UPY0(K)*ALPHA1
            VWT= VWXP*ALPHA1+VWYP*ALPHA2
            VWN=-VWXP*ALPHA2+VWYP*ALPHA1
            STRFT= STFXTP*ALPHA1+STFYTP*ALPHA2
            STRFN=-STFXTP*ALPHA2+STFYTP*ALPHA1
            CFBY=FRIC1
            ICHKBY=1
         ENDIF

!        WIND = 0 FOR NOW NEED WIND INPUT
!         WNDX = (WINDX(K1) + WINDX(K2) + WINDX(K3))/3.0
!         WNDY = (WINDY(K1) + WINDY(K2) + WINDY(K3))/3.0
         WNDX = 0.0
         WNDY = 0.0
         IF (WNDX.EQ.0.AND.WNDY.EQ.0) THEN
            WNDFT=0
            WNDFN=0
         ELSE
           CALL FORWND_ICE2D(K,ICHKBY,ALPHA1,ALPHA2,ANP,WNDX,WNDY,
     &                          WNDFT,WNDFN,WDCA,KNP)
         ENDIF

         CALL FORGRVT_ICE2D(K,ICHKBY,ALPHA1,ALPHA2,DHXP,DHYP,UM,GRVFT,
     &                      GRVFN,KNP,GRAVT)
!         WRITE(*,'(10G12.6)') K,STRFT,WNDFT,GRVFT,STRFN,WNDFN,GRVFN
         FT=STRFT+WNDFT+GRVFT
         FN=STRFN+WNDFN+GRVFN

!C	UPDATE BOUNDARY FRICTION
!C	CALCULATE NORMAL FORCE ON BOUNDARY
         IF (ICHKBY.EQ.1) THEN
            ANTH=ANP(K)*THIP(K)
            SIGXXT=SIGXX(K)*ANTH
            SIGYYT=SIGYY(K)*ANTH
            SIGXYT=SIGXY(K)*ANTH
            SIGNK=SIGXXT*ALPHA2**2+SIGYYT*ALPHA1**2
     &         -2.*SIGXYT*ALPHA1*ALPHA2
            BBB=(PM(K)/(ANP(K)*THIP(K)*RHOICE))**0.5
            SIGNKT=SIGNK/BBB
            FRN=-SIGNKT
         END IF

!C	UPDATE BED FRICTION
         IF (HHP1.LT.0) HHP1=0
            WT=AMAX1((ROI*THIP(K)-HHP1)*ANP(K)*RHOW*GRAVT,0.0)
            IF (WT.GT.1.0E-6) THEN
               CFBD=FRIC2
               ICHKBD=1
            ENDIF
!C	BOOM FRICTION ADDED
         IF (IPBOOM(K).EQ.(-2).AND.ICHKBD.EQ.0) THEN
            PARSIZ=SQRT(PM(K)/UM(K))
           IF (SBM.LT.PARSIZ) THEN
               FB=BMBUOY(JSPAN(K))
               FRIC3=BMFRIC(JSPAN(K))
               CFBD=FRIC3
               ICHKBD=1
               WT=FB/PARSIZ
           ENDIF
         END IF

         VIT=VIT0
         VIN=VIN0
         ZWATP=AMAX1(VWN**2+VWT**2,VSM)
         ZICEP=VIN**2+VIT**2
         ZWIP=(VWN-VIN)**2+(VWT-VIT)**2
         CNIP=AMIN1(CNI*THIP(K)/THI0,CNIMAX)
         CNIP=AMAX1(CNI,CNIP)

         CNB = CHESTR(K1) + CHESTR(K2) + CHESTR(K3)
         CNB = CNB/3.0
         CNIBP=(CNIP/CNB)**2

!   MODIFIED DUE TO NEW MAXIMUM CONCENTRATION FOR SKIM ICE IS NOT ANMAX
        IF ( THIP(K).GT.(THI0*1.1) ) THEN
           APPK = 1.0
        ELSE
           APPK = ANP(K)
        ENDIF

        COEF = SIGN((APPK*CNIBP*ZWIP/ZWATP)**0.75,ZWATP-ZICEP)
        COEF = AMAX1(COEF,-0.5)
        COEF = ABS(COEF/(1.0+COEF))

        IF(APPK.GT.0.0.AND.ZWIP**0.5.GT.0.001) THEN
         CWP = GRAVT * CNIP**2 / (COEF*HHP)**0.33333
        ELSE
         CWP = 0.0
        ENDIF

        PUM = UM(K)

!        KDPR = 0
!        IF(K.EQ.38) THEN
!          KDPR = K
!          WRITE(*,*) 'FORCE',ICHKBY,ICHKBD
!          WRITE(*,'(7F15.5)') STRFT,WNDFT,GRVFT,CWP,APPK
!          WRITE(*,'(7F15.3)') STRFN,WNDFN,GRVFN
!          WRITE(*,'(I6,7F15.3)') K,UPX0(K),UPY0(K),UPX(K),
!     &            UPY(K),XP(K)+XGMIN,YP(K)+YGMIN
!          WRITE(*,*)
!        ENDIF

         IF (ICHKBY.EQ.0.AND.ICHKBD.EQ.0) THEN
            CALL VFIN_ICE2D(VIT,VIN,VIT0,VIN0,VWT,VWN,FT,FN,PUM,
     &         APPK,TMN,CWP)
         ELSE
            CALL VFINBDY_ICE2D(VIT,VIN,VIT0,VIN0,VWT,VWN,FT,FN,WT,PUM,
     &         APPK,TMN,CFBY,CFBD,CWP,FRN)
         ENDIF

!     LOCAL => GLOBAL
         IF (ICHKBY.EQ.1) THEN
            UPX(K)= VIT*ALPHA1-VIN*ALPHA2
            UPY(K)= VIT*ALPHA2+VIN*ALPHA1
         ELSE
            UPX(K)=VIT
            UPY(K)=VIN
         ENDIF

!        IF(K.EQ.38) THEN
!          WRITE(*,*) 'FORCE 2'
!          WRITE(*,'(7F15.5)') STRFT,WNDFT,GRVFT,CWP
!          WRITE(*,'(7F15.3)') STRFN,WNDFN,GRVFN
!          WRITE(*,'(I6,7F15.3)') K,UPX0(K),UPY0(K),UPX(K),
!     &            UPY(K),XP(K)+XGMIN,YP(K)+YGMIN
!          WRITE(*,*)
!        ENDIF

  600 CONTINUE



      DO  K= 1, KNP
         IF (IDELTA(K).NE.2) THEN
            AVP=SQRT(UPX0(K)**2+UPY0(K)**2)
            AV=SQRT(UPX(K)**2+UPY(K)**2)
            IF (AV.LT.AVP.AND.AV.LT.STPV) THEN
              IDELTA(K)=2
            ENDIF
         ENDIF
      ENDDO

      RETURN

!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      CONTAINS
!
!-----------------------------------------------------------------------
!
        SUBROUTINE VFIN_ICE2D
     &          (VIT,VIN,VIT0,VIN0,VWT,VWN,SFT,SFN,PUM,PAN,DT,CWP)

        USE DECLARATIONS_RICE2D,ONLY: RHOW,KDPR
        IMPLICIT NONE
        DOUBLE PRECISION,INTENT(IN) :: VIT0,VIN0,SFT,SFN,DT,CWP,VWT,VWN,
     &                                 PUM,PAN
        DOUBLE PRECISION,INTENT(OUT) :: VIT,VIN
        DOUBLE PRECISION :: DKT,UWI,TFN,TFT,R1,T1,UWI2,R2,T2
     &                     ,UWI3,R3,T3,UWI4,R4,T4

!          F1(X1,Y1,X2,Y2)=SQRT((X1-X2)**2.0+(Y1-Y2)**2.0)

          DKT=RHOW*CWP
          UWI=F1(VWT,VWN,VIT0,VIN0)*PAN
          TFN=SFN+DKT*UWI*(VWN-VIN0)
          TFT=SFT+DKT*UWI*(VWT-VIT0)

!          IF(KDPR.EQ.38) THEN
!            WRITE(*,*) 'VFIN',KDPR
!            WRITE(*,'(8F15.5)') RHOW,CWP,UWI,VWT,VWN,VIT0,VIN0,PAN
!            WRITE(*,*)
!          ENDIF

          R1=DT*TFT/PUM
          T1=DT*TFN/PUM

          UWI2=F1(VWT,VWN,VIT0+R1/2.0,VIN0+T1/2.0)*PAN
          TFN=SFN+DKT*UWI2*(VWN-VIN0-T1/2.0)
          TFT=SFT+DKT*UWI2*(VWT-VIT0-R1/2.0)

          R2=DT*TFT/PUM
          T2=DT*TFN/PUM

          UWI3=F1(VWT,VWN,VIT0+R2/2.0,VIN0+T2/2.0)*PAN
          TFN=SFN+DKT*UWI3*(VWN-VIN0-T2/2.0)
          TFT=SFT+DKT*UWI3*(VWT-VIT0-R2/2.0)

          R3=DT*TFT/PUM
          T3=DT*TFN/PUM

          UWI4=F1(VWT,VWN,VIT0+R3,VIN0+T3)*PAN
          TFN=SFN+DKT*UWI4*(VWN-VIN0-T3)
          TFT=SFT+DKT*UWI4*(VWT-VIT0-R3)

          R4=DT*TFT/PUM
          T4=DT*TFN/PUM

          VIT=VIT0+(R1+2*R2+2*R3+R4)/6.0
          VIN=VIN0+(T1+2*T2+2*T3+T4)/6.0

        RETURN
        END SUBROUTINE VFIN_ICE2D

!---------------------------------------------------------
        FUNCTION F1(X1,Y1,X2,Y2)
        DOUBLE PRECISION F1,X1,Y1,X2,Y2
            F1=SQRT((X1-X2)**2.0+(Y1-Y2)**2.0)
        RETURN
        END  FUNCTION F1


        FUNCTION F3(C,P,X)
        DOUBLE PRECISION F3,C,P,X
            F3=-SIGN(C*P,X)
        RETURN
        END  FUNCTION F3

!-----------------------------------------------------------------------
!
        SUBROUTINE VFINBDY_ICE2D
     &          (VIT,VIN,VIT0,VIN0,VWT,VWN,SFT,SFN,PWT,PUM,
     &  PAN,DT,CFBY,CFBD,CWP,SFRN)

        USE DECLARATIONS_RICE2D,ONLY: RHOW
        IMPLICIT NONE
        DOUBLE PRECISION,INTENT(IN) ::VIT0,VIN0,VWT,VWN,SFT,SFN,PWT,PUM,
     &  PAN,DT,CFBY,CFBD,CWP,SFRN
        DOUBLE PRECISION,INTENT(OUT) :: VIT,VIN
        DOUBLE PRECISION :: DKT,UWI,TFT,G,A,TEMP,TFT1,DT1,DT2,AVGVT,B,
     &                      FBDT,FBDN

!C === SFT=TOTAL FORCE OF WIND DRAG, INTERNAL PRESURE AND GRAVITY IN T-DIRECTION
    !C === SFN=TOTAL FORCE OF WIND DRAG, INTERNAL PRESURE AND GRAVITY IN N-DIRECTION
          DKT=RHOW*CWP
    !C..FOR GROUNDING
          IF(CFBD.GT.0.0) GOTO 100

    !C..ONLY BOUNDARY FRICTION
          UWI=F1(VWT,VWN,VIT0,VIN0)*PAN
          TFT=SFT+DKT*UWI*(VWT-VIT0)
          G=0.0

         IF(SFRN.LE.0.0) THEN
            CALL VFIN_ICE2D(VIT,VIN,VIT0,VIN0,VWT,VWN,SFT,SFN,PUM,
     &    PAN,DT,CWP)
            RETURN
          ELSE

            IF(VIT0.EQ.0.0) GOTO 200
              A=VIT0
              CALL VFIN1_ICE2D(VIT,VIN,VIT0,VIN0,VWT,VWN,SFT,SFN,PUM,
     &      PAN,DT,CWP,A,CFBY,G,SFRN)
              IF(VIT*VIT0.GE.0.0) RETURN
              IF(VIT0*TFT.GT.0.0) THEN
                VIT=0.0
                GOTO 203
              ELSE
                GOTO 201
              ENDIF

          ENDIF

  200      A=TFT
          CALL VFIN1_ICE2D(VIT,VIN,VIT0,VIN0,VWT,VWN,SFT,SFN,PUM,
     &  PAN,DT,CWP,A,CFBY,G,SFRN)
           IF(VIT*TFT.GE.0.0) RETURN
           VIT=0.0
           GOTO 203

  201    TEMP=0.0
         IF(SFRN.GT.0.0) TEMP=-SIGN(G+CFBY*SFRN,A)
         TFT1=TFT+TEMP
         DT1=-PUM*VIT0/TFT1
         IF(DT1.GE.DT) THEN
           VIT=0.0
           GOTO 203
         ELSE
           DT2=DT-DT1
           IF(ABS(TEMP).GE.ABS(TFT)) THEN
             VIT=0.0
             GOTO 203
           ELSE
             TEMP=-TEMP
             VIT=(TFT+TEMP)*DT2/PUM
             GOTO 203
           ENDIF
         ENDIF
  203    AVGVT=0.5*(VIT+VIT0)
         CALL VFIN2_ICE2D(AVGVT,VIN,VIN0,VWT,VWN,SFN,PUM,PAN,DT,CWP)
         RETURN
  100    A=VIT0
         IF(VIT0.EQ.0.0) A=SFT
         B=VIN0
         IF(VIN0.EQ.0.0) B=SFN
         FBDT=F3(CFBD,PWT,A)
         FBDN=F3(CFBD,PWT,B)
         IF(CFBY.GT.0) THEN
           FBDT=FBDT+F3(CFBY,SFRN,A)
         ENDIF
         CALL VFF_ICE2D(VIT0,VIT,SFT,FBDT,DT,PUM)
         CALL VFF_ICE2D(VIN0,VIN,SFN,FBDN,DT,PUM)

        RETURN
        END SUBROUTINE VFINBDY_ICE2D

!-----------------------------------------------------------------------
!
        SUBROUTINE VFIN1_ICE2D
     &          (VIT,VIN,VIT0,VIN0,VWT,VWN,SFT,SFN,PUM,
     &      PAN,DT,CWP,A,CFBY,G,SFRN)

        USE DECLARATIONS_RICE2D,ONLY: RHOW
        IMPLICIT NONE
        DOUBLE PRECISION,INTENT(IN) ::VIT0,VIN0,VWT,VWN,SFT,SFN,PUM,
     &      PAN,DT,CWP,A,CFBY,G,SFRN
        DOUBLE PRECISION,INTENT(OUT) :: VIT,VIN
        DOUBLE PRECISION :: DKT,UWI,TFN,TFT,R1,T1,UWI2,R2,T2
     &                     ,UWI3,R3,T3,UWI4,R4,T4,TEMP

!     ---- FORCE BALANCE WITH WATER DRAG
          DKT=RHOW*CWP

          UWI=F1(VWT,VWN,VIT0,VIN0)*PAN
          TFN=SFN+DKT*UWI*(VWN-VIN0)
          TFT=SFT+DKT*UWI*(VWT-VIT0)
          TEMP=0.0
          IF(SFRN.GT.0.0) TEMP=-SIGN(G+CFBY*SFRN,A)
          TFT=TFT+TEMP

          R1=DT*TFT/PUM
          T1=DT*TFN/PUM

          UWI2=F1(VWT,VWN,VIT0+R1/2.0,VIN0+T1/2.0)*PAN
          TFN=SFN+DKT*UWI2*(VWN-VIN0-T1/2.0)
          TFT=SFT+DKT*UWI2*(VWT-VIT0-R1/2.0)
          TEMP=0.0
          IF(SFRN.GT.0.0) TEMP=-SIGN(G+CFBY*SFRN,A)
          TFT=TFT+TEMP

          R2=DT*TFT/PUM
          T2=DT*TFN/PUM

          UWI3=F1(VWT,VWN,VIT0+R2/2.0,VIN0+T2/2.0)*PAN
          TFN=SFN+DKT*UWI3*(VWN-VIN0-T2/2.0)
          TFT=SFT+DKT*UWI3*(VWT-VIT0-R2/2.0)
           TEMP=0.0
          IF(SFRN.GT.0.0) TEMP=-SIGN(G+CFBY*SFRN,A)
          TFT=TFT+TEMP

          R3=DT*TFT/PUM
          T3=DT*TFN/PUM

          UWI4=F1(VWT,VWN,VIT0+R3,VIN0+T3)*PAN
          TFN=SFN+DKT*UWI4*(VWN-VIN0-T3)
          TFT=SFT+DKT*UWI4*(VWT-VIT0-R3)
          TEMP=0.0
          IF(SFRN.GT.0.0) TEMP=-SIGN(G+CFBY*SFRN,A)
          TFT=TFT+TEMP

          R4=DT*TFT/PUM
          T4=DT*TFN/PUM

          VIT=VIT0+(R1+2*R2+2*R3+R4)/6.0
          VIN=VIN0+(T1+2*T2+2*T3+T4)/6.0

        RETURN
        END SUBROUTINE VFIN1_ICE2D
!-----------------------------------------------------------------------
!
        SUBROUTINE VFIN2_ICE2D
     &          (VIT,VIN,VIN0,VWT,VWN,SFN,PUM,PAN,DT,CWP)

        USE DECLARATIONS_RICE2D,ONLY: RHOW
        IMPLICIT NONE
        DOUBLE PRECISION,INTENT(IN) ::VIN0,VWT,VWN,SFN,PUM,PAN,DT,CWP
        DOUBLE PRECISION,INTENT(OUT) :: VIT,VIN
        DOUBLE PRECISION :: DKT,UWI,TFN,T1,UWI2,T2,UWI3,T3,UWI4,T4

!     ---- FORCE BALANCE WITH WATER DRAG
          DKT = RHOW*CWP

          UWI=F1(VWT,VWN,VIT,VIN0)*PAN
          TFN=SFN+DKT*UWI*(VWN-VIN0)

          T1=DT*TFN/PUM

          UWI2=F1(VWT,VWN,VIT,VIN0+T1/2.0)*PAN
          TFN=SFN+DKT*UWI2*(VWN-VIN0-T1/2.0)

          T2=DT*TFN/PUM

          UWI3=F1(VWT,VWN,VIT,VIN0+T2/2.0)*PAN
          TFN=SFN+DKT*UWI3*(VWN-VIN0-T2/2.0)

          T3=DT*TFN/PUM

          UWI4=F1(VWT,VWN,VIT,VIN0+T3)*PAN
          TFN=SFN+DKT*UWI4*(VWN-VIN0-T3)

          T4=DT*TFN/PUM

          VIN=VIN0+(T1+2*T2+2*T3+T4)/6.0

        RETURN
        END SUBROUTINE VFIN2_ICE2D

!-----------------------------------------------------------------------
!
        SUBROUTINE VFF_ICE2D
     &          (V0,V1,FT,FF,DT,PUM)

        IMPLICIT NONE
        DOUBLE PRECISION,INTENT(IN) ::V0,FT,DT,PUM
        DOUBLE PRECISION,INTENT(INOUT) ::FF
        DOUBLE PRECISION,INTENT(OUT) :: V1
        DOUBLE PRECISION :: DT1,DT2

        IF(V0.EQ.0.0) THEN
          IF(ABS(FF).GE.ABS(FT)) THEN
             V1=0.0
             RETURN
          ELSE
              V1=(FT+FF)*DT/PUM
              RETURN
          ENDIF
        ELSE

          IF(FT.EQ.0.0) THEN
            DT1=-PUM*V0/FF
            IF(DT1.LE.DT) THEN
              V1=0.0
              RETURN
            ELSE
              V1=V0+FF*DT/PUM
              RETURN
            ENDIF
          ELSE
            IF(V0*FT.GT.0.0) THEN
              IF(ABS(FT).GE.ABS(FF)) THEN
                V1=V0+(FF+FT)*DT/PUM
                RETURN
              ELSE
                DT1=-PUM*V0/(FF+FT)
                IF(DT1.LE.DT) THEN
                    V1=0.0
                    RETURN
                ELSE
                    V1=V0+(FF+FT)*DT/PUM
                    RETURN
                ENDIF
             ENDIF
           ELSE
              DT1=-PUM*V0/(FF+FT)
              IF(DT1.GE.DT) THEN
                  V1=V0+(FF+FT)*DT/PUM
                  RETURN
              ELSE
                  DT2=DT-DT1
                  IF(ABS(FF).GE.ABS(FT)) THEN
                      V1=0.0
                      RETURN
                  ELSE
                      FF=-FF
                      V1=(FT+FF)*DT2/PUM
                      RETURN
                  ENDIF
              ENDIF
           ENDIF
          ENDIF
        ENDIF

        RETURN
        END SUBROUTINE VFF_ICE2D

!-----------------------------------------------------------------------
!
      END SUBROUTINE PARVEL_ICE2D