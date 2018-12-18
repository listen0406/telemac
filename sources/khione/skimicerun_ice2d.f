!                    ************************
                   SUBROUTINE SKIMICERUN_ICE2D
!                    ************************
!
     &(NPOIN,U,V,H,TCR,VZ,VB,WS,ANFEM,TW,NODE1,NODE2,
     & NODE3,AIRE,MAXPAR,UM0,XP0,YP0,UPX0,UPY0,UM,NSORT,
     & NELEM,ICEREGION,KNP,XP,YP,UPX,UPY,NPARELM,ANP,THIP,HPX,HPY,AREAP
     & ,PMS,PMF,PM,THIPS,THIPF,THI0P,ICETYPEP,ICEORGP,EP,DUDXT,DVDYT,
     & DUDYDVDXT,SIGXX,SIGYY,SIGXY,HYDROPR,NTOTALPARCELS,
     & XFEM,YFEM,ISBORDER,NECODE,NPARSINEL)

       USE DECLARATIONS_RICE2D, ONLY: RHOICE,ROI,ANMAXSKIM,PHI,
     &                                HI0,VCRSKM,GRAVT,EF,PJ,ANMAX,
     & XGMIN,YGMIN
       IMPLICIT NONE
       INTEGER,INTENT(IN) :: NPOIN,NELEM,MAXPAR,NODE1(NELEM),
     &                       NODE2(NELEM),NODE3(NELEM),NECODE(NELEM)
       INTEGER,INTENT(INOUT) :: ISBORDER(NPOIN),ICEREGION(NPOIN),
     &                          KNP,NPARELM(MAXPAR),ICEORGP(MAXPAR),
     &                          NSORT(MAXPAR),NPARSINEL(NELEM),
     &                          ICETYPEP(MAXPAR),NTOTALPARCELS
       DOUBLE PRECISION,INTENT(IN) :: U(NPOIN),V(NPOIN),H(NPOIN),
     &                                XFEM(NPOIN),
     &                                YFEM(NPOIN),TW(NPOIN),AIRE(NELEM)
       DOUBLE PRECISION,INTENT(IN) :: TCR(NPOIN),VB(NPOIN),VZ(NPOIN),
     &                                WS(NPOIN)
       DOUBLE PRECISION, INTENT(INOUT) :: ANFEM(NPOIN),
     &                                    XP(MAXPAR),YP(MAXPAR),
     & UPX(MAXPAR),UPY(MAXPAR),HPX(MAXPAR),HPY(MAXPAR),EP(MAXPAR),
     & UM(MAXPAR),ANP(MAXPAR),THI0P(MAXPAR),THIPS(MAXPAR),THIPF(MAXPAR),
     & PMS(MAXPAR),PMF(MAXPAR),AREAP(MAXPAR),XP0(MAXPAR),YP0(MAXPAR),
     & UPX0(MAXPAR),UPY0(MAXPAR),PM(MAXPAR),DUDXT(MAXPAR),DVDYT(MAXPAR),
     & DUDYDVDXT(MAXPAR),SIGXX(MAXPAR),SIGYY(MAXPAR),SIGXY(MAXPAR),
     & THIP(MAXPAR),HYDROPR(MAXPAR),UM0(MAXPAR)
       INTEGER I,K,MJ,NIE,K1,K2,K3,NPS,KP,ICETYPEE(NELEM)
       DOUBLE PRECISION HTW1,HTW2,HTW3,TWAVE,TCRAVE,VBAVE,VZAVE,VE_K0,
     &                  VE_Q,HYDRO_PR,VE_PR,DDAI,ANAVE,DDMI,DMS(NELEM),
     &                  DAS(NELEM),AIE(NELEM),AWE(NELEM),TSKIM0

       DO 30 I = 1, NELEM
          DMS(I) = 0.0 ! DMS = ELEMENTAL CHANGE IN SURFACE ICE MASS
          DAS(I) = 0.0 ! DAS = ELEMENTAL CHANGE IN SURFACE ICE AREA
          AIE(I) = 0.0
          AWE(I) = 0.0 ! TOTAL OF OPEN WATER AREA OF ALL PARCELS IN ELEMENT
          ICETYPEE(I) = 0
 30   CONTINUE

      DO 40 K = 1, KNP
          NIE = NPARELM(K)
          IF ( NIE.GE.1.AND.NIE.LE.NELEM ) THEN
              AIE(NIE) = AIE(NIE) + AREAP(K) * ANP(K)
              AWE(NIE) = AWE(NIE) + AREAP(K) * (1 - ANP(K))
              IF (ICETYPEP(K).EQ.1) ICETYPEE(NIE) = 1
          END IF         ! ICETYPEP = 1, STOPPED PARCEL, 0 = MOVING PARCEL
 40   CONTINUE

      MJ = 0
      DO 60 I = 1, NELEM
!C	SKIP THE ELEMENTS ALONG INFLOW AND OUTFLOW BOUNDARY
        IF (NECODE(I).GE.3.AND.NECODE(I).LE.5) GOTO 60

        K1 = NODE1(I)
        K2 = NODE2(I)
        K3 = NODE3(I)
        IF (ISBORDER(K1).GT.0.AND.ISBORDER(K2).GT.0
     &      .AND.ISBORDER(K3).GT.0) GO TO 60

!C	DRY ELEMENTS, NO PARCEL WILL BE CREATED, INCLUDE HANS, JM-JAN-09
        HTW1 = H(K1)
        HTW2 = H(K2)
        HTW3 = H(K3)
        IF(HTW1.LT.0.0.AND.HTW2.LT.0.0.AND.HTW3.LT.0.0) GO TO 60

        NPS = NPARSINEL(I)
        TWAVE = (TW(K1) + TW(K2) + TW(K3)) / 3.0
        TCRAVE = (TCR(K1) + TCR(K2) + TCR(K3)) / 3.0
        VBAVE = (VB(K1) + VB(K2) + VB(K3)) / 3.0
        VZAVE = (VZ(K1) + VZ(K2) + VZ(K3)) / 3.0
        ANAVE = (ANFEM(K1) + ANFEM(K2) + ANFEM(K3)) / 3.0

        TSKIM0 = HI0
         IF(ICEREGION(K1).EQ.2) ICEREGION(K1) = 0
         IF(ICEREGION(K2).EQ.2) ICEREGION(K2) = 0
         IF(ICEREGION(K3).EQ.2) ICEREGION(K3) = 0

        IF (TCR(K1).LT.0.0.AND.VB(K1).GT.1.1*VZ(K1).AND.WS(K1).LT.VCRSKM
     & .AND.TCR(K2).LT.0.0.AND.VB(K2).GT.1.1*VZ(K2).AND.WS(K2).LT.VCRSKM
     & .AND.TCR(K3).LT.0.0.AND.VB(K3).GT.1.1*VZ(K3).AND.WS(K3).LT.VCRSKM
     &  ) THEN

	      IF (ICEREGION(K1).LE.1) ICEREGION(K1) = 2  ! SKIM ICE REGION
	      IF (ICEREGION(K2).LE.1) ICEREGION(K2) = 2
	      IF (ICEREGION(K3).LE.1) ICEREGION(K3) = 2

       IF (NPS.EQ.0) THEN  ! NO PARCELS IN CURRENT ELEMENT
          KP=KNP+1           ! CREATE NEW THERMAL PARCEL
          KNP=KP
          IF (KNP.GT.MAXPAR) THEN
              WRITE(*,*) 'TOTAL PARCEL NUMBER EXCEEDS MAXPAR!'
              STOP
          ENDIF

         NSORT(KP) = KP
         UPX0(KP) = (U(K1)+U(K2)+U(K3))/3.0
         UPY0(KP) = (V(K1)+V(K2)+V(K3))/3.0
         UPX(KP) = UPX0(KP)  ! INITIAL PARCEL VELOCITIES
         UPY(KP) = UPY0(KP)
         XP0(KP) = (XFEM(K1)+XFEM(K2)+XFEM(K3))/3.0
         YP0(KP) = (YFEM(K1)+YFEM(K2)+YFEM(K3))/3.0
         ANP(KP) = ANMAXSKIM  ! USUALLY ANMAXSKIM = 1.0
         EP(KP) = 1.0 - ANP(KP)
         UM(KP) = RHOICE * ANMAXSKIM * TSKIM0
         UM0(KP) = UM(KP)
         THIPS(KP) = TSKIM0
         THI0P(KP) = TSKIM0
         THIPF(KP) = 0.0  ! INITIAL PARCEL HAS NO FRAZIL
         XP(KP) = XP0(KP)  ! INITIAL PARCEL LOCATIONS, SEE ABOVE
         YP(KP) = YP0(KP)
         HPX(KP) = SQRT(AIRE(I))  ! NEW PARCEL SIZE ABOUT ELEMENT SIZE
         HPY(KP) = HPX(KP)
         AREAP(KP) = AIRE(I)
         PMS(KP) = UM(KP) * AREAP(KP)
         PMF(KP)  = 0.0
         PM(KP) = PMS(KP) + PMF(KP)
         ICEORGP(KP) = 1
         NPARELM(KP) = I
  !C	STRESS INFORMATION, NOT DONE FOR MASS EXCHANGE PARCEL CREATION, CA .NE. TO 1 THOUGH
         DUDXT(KP) = 0.
         DVDYT(KP) = 0.
         DUDYDVDXT(KP) = 0.
         THIP(KP) = THIPS(KP)
         VE_K0 = 1.0 - SIN(PHI)
         VE_Q  = (ANP(KP)/ANMAXSKIM)**PJ
         HYDRO_PR = 0.5*(1.0-ROI)*RHOICE*GRAVT*THIP(KP)*VE_Q
         HYDROPR(KP) = HYDRO_PR
         VE_PR = VE_K0 * HYDRO_PR
         SIGXX(KP) = - VE_PR
         SIGYY(KP) = - VE_PR
         SIGXY(KP) = 0.0
         ICETYPEP(KP) = 0
         MJ = MJ + 1
       ENDIF

        IF (NPS.GT.0.AND.ANAVE.LT.ANMAXSKIM) THEN
           DAS(I) = AIRE(I) * (ANMAXSKIM - ANAVE)
       		  DMS(I) = DAS(I) * TSKIM0 * RHOICE  ! TOTAL SKIM ICE MASS
        END IF                               ! PRODUCED IN CURRENT ELEMENT
		   		                                 ! TSKIM0 = 0.001 (HI0)
      ENDIF                                 ! ANMAXSKIM = 1.0 (*.PAR)
  60  CONTINUE

      IF (MJ > 0) THEN
        NTOTALPARCELS = NTOTALPARCELS + MJ
      END IF

      DO 70 K = 1, KNP      ! ADD NEW SKIM ICE TO ALL EXISTING PARCELS
          NIE=NPARELM(K)

          IF (NIE.LE.0) GO TO 70
          NPS = NPARSINEL(NIE)
!           REQUIRED DMS > 1E-5, WATCH AWE HERE
!	          IF NO PARCELS PREVIOUSLY, AWE SHOULD BE 0
          IF (NPS.GE.1.AND.AWE(NIE).GT.0.0.AND.DMS(NIE).GT.1E-5.
     &    	  AND.ICETYPEE(NIE).EQ.0.AND.ICEREGION(NODE1(NIE)).EQ.2.
     &        AND.ICEREGION(NODE2(NIE)).EQ.2.AND.ICEREGION(NODE3(NIE)).
     &        EQ.2.AND.ANP(K).LT.ANMAXSKIM) THEN
              AREAP(K) = (PMS(K) + PMF(K)) /
     &              (RHOICE * (THIPS(K) + (1-EF) * THIPF(K)) * ANP(K) )
              DDMI = AREAP(K) * (1.0 - ANP(K)) * DMS(NIE) / AWE(NIE) !(7.5A)
!	      IF (DDMI.LT.0.0) THEN  ! MONITOR HERE ***
!	          WRITE(*,*)'DDMI < 0 (NOT RIGHT)', DDMI
!	          DDMI = 0.0
!           STOP
!	      END IF
           DDAI = DDMI / ( TSKIM0 * RHOICE)  ! PARCEL ICE AREA CHANGE (7.5B)
           PMS(K) = PMS(K) + DDMI  ! NEW SKIM ICE MASS ENTIRELY SURFACE ICE
           IF (AREAP(K)*(1 - ANP(K)).LT.DDAI) THEN
             AREAP(K) = AREAP(K) * ANP(K) + DDAI  ! PARCEL AREA WILL RISE
           END IF
           ANP(K) = ANMAXSKIM
           THIPS(K) = PMS(K) / RHOICE / AREAP(K) / ANP(K)
           THIPF(K) = PMF(K) / RHOICE / AREAP(K) / ANP(K) / (1 - EF)
           UM(K) = (PMS(K) + PMF(K)) / AREAP(K)
           UM0(K) = UM(K)
           HPX(K) = SQRT(AREAP(K))
           HPY(K) = HPX(K)
         ENDIF
  70	CONTINUE

      RETURN
      END SUBROUTINE SKIMICERUN_ICE2D