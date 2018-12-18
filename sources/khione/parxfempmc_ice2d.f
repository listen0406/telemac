!                    *****************
                  SUBROUTINE PARXFEMPMC_ICE2D
!                    *****************
!
     &( KNP,NPOIN,XFEM,YFEM,JAMFEM,ANFEM,THIFEMS,THIFEMF,ICETYPEP,
     & UICE,VICE,VB,VZ,THIFEM,DTHIFEM,DHIOUT,NSORT,XP,YP,HPX,HPY,
     & UPX,UPY,THIPS,THIPF,AREAP,TISP,PMS,PMF,PM,PMCRUST,UM,IPBOOM,
     & NAPHA,NAPHABM,TISFEM,TIPFEM)

      USE DECLARATIONS_RICE2D,ONLY: NLB,KLB,KLE,NBM,XBM,YBM,HPI0,
     &                              THI0,NODELB,PAPHA1,PAPHA2,
     &                              PARDIS,PAPHABM1,PAPHABM2,PARDISBM,
     &                              RHOICE,ANMAXSKIM,ANMAXFRA,
     &                              ANMAX,EF,ITHIMAX
      IMPLICIT NONE
      INTEGER,INTENT(IN) :: KNP,NPOIN,JAMFEM(NPOIN),
     &                      NAPHABM(KNP,2),NSORT(KNP),ICETYPEP(KNP),
     &                      IPBOOM(KNP),NAPHA(KNP)
      DOUBLE PRECISION,INTENT(IN) :: XFEM(NPOIN),YFEM(NPOIN),PM(KNP),
     &                               HPX(KNP),HPY(KNP),UPX(KNP),UPY(KNP)
     &                               ,PMS(KNP),PMF(KNP),VB(NPOIN),
     &                               VZ(NPOIN),TISP(KNP)
      DOUBLE PRECISION,INTENT(INOUT) :: UM(KNP),THIPS(KNP),PMCRUST(KNP),
     &                                  THIPF(KNP),AREAP(KNP),XP(KNP),
     &                                  YP(KNP),UICE(NPOIN),
     &                                  VICE(NPOIN),THIFEMS(NPOIN),
     &                                  THIFEMF(NPOIN),ANFEM(NPOIN),
     &                                  THIFEM(NPOIN),DTHIFEM(NPOIN),
     &                                  TISFEM(NPOIN),TIPFEM(NPOIN),
     &                                  DHIOUT(NPOIN)
      DOUBLE PRECISION:: CFH,IP,SUMW,SUMX,SUMY,SUMAN,SUMTHIS,SUMTHIF,RR,
     &                   XI,YI,XJ,YJ,XJ0,YJ0,DX,DPX,DPY,X3,Y3,X4,Y4,
     &                   UMFEMS,UMFEMF,
     &                   UMFEMCRUST,WNM,DWX,DWY,W,HXJ,HYJ,S,THII,ANMAXN,
     &                   ETHI,THIFEM1
      INTEGER I,K,J,J1,NXT,I1,IB,IE,N1,N2,ICROSS,KNN,KNNBM1,KNNBM2

      CFH = 2.5
      IP = 1.0

      DO 110 K = 1, NPOIN
         IF(JAMFEM(K).LE.-2) GO TO 110

         XI=XFEM(K)
         YI=YFEM(K)

         SUMW = 0.0
         SUMAN = 0.0
         SUMX = 0.0
         SUMY = 0.0
         SUMTHIS = 0.0
         SUMTHIF = 0.0

         DO 120 J = 1, KNP
            NXT = NSORT(J)
            XJ = XP(NXT)
            YJ = YP(NXT)
            DX=XI-XJ
            DPX=CFH*HPI0
            DPY=DPX

            IF(DX.GT.DPX) GOTO 120
            IF(DX.LT.-DPX) GOTO 130
            IF(ABS(YI-YJ).GT.DPY) GOTO 120
!  CHECK IF THE PARCEL IS ON THE OPPOSITE OF A LAND BOUNDARY
            DO I1 = 1, NLB
               IB = KLB(I1)
               IE = KLE(I1)
               DO J1 = IB, IE - 1
                  N1 = NODELB(J1)
                  N2 = NODELB(J1+1)
                  X3 = XFEM(N1)
                  Y3 = YFEM(N1)
                  X4 = XFEM(N2)
                  Y4 = YFEM(N2)
               CALL CROSSINGCHECK_ICE2D(XI,YI,XJ,YJ,X3,Y3,X4,Y4,ICROSS)
	            IF(ICROSS.EQ.1) GO TO 120
	         ENDDO
	      ENDDO

!      CHECK IF THE PARCEL IS ON THE OPPOSITE OF A BOOM
            DO I=1,NBM
               X3=XBM(1,I)
               Y3=YBM(1,I)
               X4=XBM(2,I)
               Y4=YBM(2,I)
             CALL CROSSINGCHECK_ICE2D(XI,YI,XJ,YJ,X3,Y3,X4,Y4,ICROSS)
               IF(ICROSS.EQ.1) GO TO 120
	      ENDDO
            RR = ((XJ - XI)**2+(YJ-YI)**2)**IP
            SUMW = SUMW + 1./ (RR + 1.0E-5)
            SUMX = SUMX + UPX(NXT) / (RR + 1.0E-5)
            SUMY = SUMY + UPY(NXT) / (RR + 1.0E-5)

            SUMTHIS = SUMTHIS + THIPS(NXT) / (RR + 1.0E-5)
            SUMTHIF = SUMTHIF + THIPF(NXT) / (RR + 1.0E-5)
  120    CONTINUE
  130    CONTINUE
         IF (SUMW.LT.0.00001) THEN
            UICE(K)=0.0
            VICE(K)=0.0
            THIFEMS(K) = 0.0
            THIFEMF(K) = 0.0
         ELSE
            UICE(K)=SUMX/SUMW
            VICE(K)=SUMY/SUMW
            THIFEMS(K) = SUMTHIS / SUMW
            THIFEMF(K) = SUMTHIF / SUMW
         END IF

  110 CONTINUE
        
!      	CALCULATE ICE MASS DENSITY ON NODES USING SPH KERNEL ESTIMATION
       DO K=1,KNP  ! STOPPED ICE PARCELS
          IF ( ICETYPEP(K).EQ.1) THEN
             PMCRUST(K) = AREAP(K) * TISP(K) * RHOICE
          ELSE
             PMCRUST(K) = 0
          END IF
       END DO

       DO 10 K = 1, NPOIN
         IF ( JAMFEM(K).LE.-2) GO TO 10  ! FOR NODE IN OPEN WATER AND ONE THE ICE ISLAND EDGE
         UMFEMS = 0.0
         UMFEMF = 0.0
         UMFEMCRUST = 0.0
	        WNM = 0
         XI=XFEM(K)
         YI=YFEM(K)

        DO 20 J=1,KNP
            NXT=NSORT(J)
            XJ=XP(NXT)
            YJ=YP(NXT)
            HXJ=HPX(NXT)
            HYJ=HPY(NXT)
            DX=XI-XJ
            DPX=CFH*HPI0
            DPY=DPX
            IF(DX.GT.DPX) GOTO 20
            IF(DX.LT.-DPX) GOTO 30
            IF(ABS(YI-YJ).GT.DPY) GOTO 20

            KNN=NAPHA(NXT)
            KNNBM1=NAPHABM(NXT,1)
            KNNBM2=NAPHABM(NXT,2)

!	CHECK IF THE PARCEL IS ON THE OPPOSITE OF A LAND BOUNDARY
            DO I1 = 1, NLB
               IB = KLB(I1)
               IE = KLE(I1)
               DO J1 = IB, IE - 1
                  N1 = NODELB(J1)
                  N2 = NODELB(J1+1)
                  X3 = XFEM(N1)
                  Y3 = YFEM(N1)
                  X4 = XFEM(N2)
                  Y4 = YFEM(N2)
                CALL CROSSINGCHECK_ICE2D(XI,YI,XJ,YJ,X3,Y3,X4,Y4,ICROSS)
                IF(ICROSS.EQ.1) GO TO 20
              ENDDO
            ENDDO
!	      CHECK IF THE PARCEL IS ON THE OPPOSITE OF A BOOM
            DO I=1,NBM
               X3=XBM(1,I)
               Y3=YBM(1,I)
               X4=XBM(2,I)
               Y4=YBM(2,I)
               CALL CROSSINGCHECK_ICE2D(XI,YI,XJ,YJ,X3,Y3,X4,Y4,ICROSS)
	             IF(ICROSS.EQ.1) GO TO 20
            ENDDO
            CALL KERNEL_ICE2D(XI,YI,XJ,YJ,HXJ,HYJ,HXJ,HYJ,W,DWX,DWY,0)
            UMFEMS=UMFEMS+PMS(NXT)*W
            UMFEMF=UMFEMF+PMF(NXT)*W
            UMFEMCRUST=UMFEMCRUST + PMCRUST(NXT)*W
            WNM = WNM + PM(NXT)/UM(NXT)*W

!    UPDATE IMAGE PARCEL DATA
            IF (KNN.NE.0) THEN
               S=PARDIS(KNN)
               XJ0=XJ-2.0*S*PAPHA2(KNN)
               YJ0=YJ+2.0*S*PAPHA1(KNN)
            CALL KERNEL_ICE2D(XI,YI,XJ0,YJ0,HXJ,HYJ,HXJ,HYJ,W,DWX,DWY,0)
               UMFEMS=UMFEMS+PMS(NXT)*W
               UMFEMF=UMFEMF+PMF(NXT)*W
               UMFEMCRUST=UMFEMCRUST + PMCRUST(NXT)*W
               WNM = WNM + PM(NXT)/UM(NXT)*W
            ENDIF

            IF (KNNBM1.NE.0.AND.IPBOOM(NXT).EQ.-1) THEN
               S=PARDISBM(KNNBM1)
               XJ0=XJ-2.0*S*PAPHABM2(KNNBM1)
               YJ0=YJ+2.0*S*PAPHABM1(KNNBM1)
            CALL KERNEL_ICE2D(XI,YI,XJ0,YJ0,HXJ,HYJ,HXJ,HYJ,W,DWX,DWY,0)
               UMFEMS=UMFEMS+PMS(NXT)*W
               UMFEMF=UMFEMF+PMF(NXT)*W
               UMFEMCRUST=UMFEMCRUST + PMCRUST(NXT)*W
               WNM = WNM + PM(NXT)/UM(NXT)*W
            ENDIF

            IF (KNNBM2.NE.0.AND.IPBOOM(NXT).EQ.-1) THEN
               S=PARDISBM(KNNBM2)
               XJ0=XJ-2.0*S*PAPHABM2(KNNBM2)
               YJ0=YJ+2.0*S*PAPHABM1(KNNBM2)
            CALL KERNEL_ICE2D(XI,YI,XJ0,YJ0,HXJ,HYJ,HXJ,HYJ,W,DWX,DWY,0)
               UMFEMS=UMFEMS+PMS(NXT)*W
               UMFEMF=UMFEMF+PMF(NXT)*W
               UMFEMCRUST=UMFEMCRUST + PMCRUST(NXT)*W
               WNM = WNM + PM(NXT)/UM(NXT)*W
            ENDIF
  20     CONTINUE
  30     CONTINUE

!	KERNEL NORMALIZATION AS IN CSPH (KEEP FOR MORE TESTING)
        IF (WNM.LT.0.25) THEN
          UMFEMS = 0.
          UMFEMF = 0.
          UMFEMCRUST = 0.
        ELSE
          UMFEMS = UMFEMS / WNM
          UMFEMF = UMFEMF / WNM
          UMFEMCRUST = UMFEMCRUST / WNM
        ENDIF

!!        WNORM(K)=WNM
  !C     CHECK SINGLE LAYER THICKNESS
  !C         THII = THIFEMS(K) + THIFEMF(K) * (1.0 - EF)
        THII = THIFEMS(K)
        IF (THIFEMS(K).GT.THI0) THII = THI0

        IF (WNM.GE.0.25.AND.THII.GT.1.E-5) THEN
          ANFEM(K)=  UMFEMS / (THII * RHOICE)

!	CHECK MAXIMUM CONCENTRATION IN DIFFERENT REGIONS
        IF ( VB(K).GT.VZ(K) ) THEN
           ANMAXN = ANMAXSKIM
        ELSE
           ANMAXN = ANMAXFRA
        END IF
           !FOR DYNAMIC ICE JAM, USE ANMAX
        IF ( THIFEMS(K).GT.(1.1*THI0)) ANMAXN=ANMAX

        IF (ANFEM(K).GT.ANMAXN) THEN
           ANFEM(K) = ANMAXN
           THIFEMS(K) = UMFEMS / (RHOICE * ANMAXN)
        END IF

        THIFEMF(K) = UMFEMF / (RHOICE * ANFEM(K)) / (1.0 - EF)

        IF ((THIFEMS(K)+THIFEMF(K)).GT.(1.1*THI0)) THEN
            ANFEM(K) = ANMAXN
            THIFEMS(K) = UMFEMS / (RHOICE * ANFEM(K))
            THIFEMF(K) = UMFEMF / (RHOICE * ANFEM(K) * (1.0 - EF))
        END IF

        TISFEM(K) = UMFEMCRUST / RHOICE

        ELSE
           ANFEM(K)=0.0
           THIFEMS(K)=0.0
           THIFEMF(K)=0.0
           UICE(K)=0.0
           VICE(K)=0.0
           TISFEM(K) = 0.0
        END IF

! CRUST ICE THICKNESS/NI
        ETHI = TISFEM(K)/(AMAX1(ANFEM(K),1.0E-6))
        TIPFEM(K) = THIFEMS(K) + THIFEMF(K) - ETHI
        IF (TIPFEM(K).LT.0) THEN
            TIPFEM(K) = 0.
        ENDIF

        THIFEM1 = THIFEM(K)
!**************************************************************
!	   THIFEM(K) = THIFEMS(K) + THIFEMF(K) + HUN(K)

        THIFEM(K) = TISFEM(K) + TIPFEM(K)
        DTHIFEM(K) = (THIFEM(K) - THIFEM1) / FLOAT(ITHIMAX)
      ! FBH FEB. 2014 FOR OUTPUT
        DHIOUT(K) = THIFEM(K) - THIFEM1
        THIFEM(K) = THIFEM1
   10 CONTINUE

      RETURN
      END SUBROUTINE PARXFEMPMC_ICE2D