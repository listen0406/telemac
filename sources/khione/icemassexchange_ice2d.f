!                  ********************************
                   SUBROUTINE ICEMASSEXCHANGE_ICE2D
!                  ********************************
     &(NPOIN,U,V,H,TCR,VZ,VB,ANFEM,CV,TINTVL,NODE1,NODE2,
     & NODE3,AIRE,MAXPAR,UM0,XP0,YP0,UPX0,UPY0,UM,NSORT,
     & NELEM,ICEREGION,KNP,XP,YP,UPX,UPY,NPARELM,ANP,THIP,HPX,HPY,AREAP
     & ,PMS,PMF,PM,THIPS,THIPF,THI0P,ICETYPEP,ICEORGP,DUDXT,DVDYT,
     & DUDYDVDXT,SIGXX,SIGYY,SIGXY,HYDROPR,NTOTALPARCELS,
     & XFEM,YFEM,ISBORDER,NECODE,NPARSINEL,VBB,THETA0,THETA1,
     & BETA1,THIFEMF,THIFEM)
!
!***********************************************************************
! TELEMAC2D   V8P0                                   19/12/2018
!***********************************************************************
!
!brief    ICE MASS EXCHANGE (TO BE MORE EXPLICIT)
!
!history  FENGBIN.(UK) S. BOURBAN & R. ATA
!+        24/12/2018
!+        V8P0
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| AT             |-->|
!| WINDX,WINDY    |-->|
!| PLUIE          |-->|
!| MESH           |-->|
!| MAXFRO         |-->|
!| MARDAT,MARTIM  |-->|
!| NPOIN          |-->|
!| NELEM,NELMAX   |-->|
!| CHESTR         |-->|
!| U              |-->|
!| V              |-->|
!| H              |-->|
!| X,Y            |-->|
!| INDT          |-->| INDEX OF TEMPERATURE IN TRACER TABLE
!| T              |-->| TABLE OF ALL TRACERS (TEMPERATURE,FRAZIL,ETC.)
!| T1,T2,T3       |<->| WORKING ARRAYS
!| ZF             |-->| BATHYMTRY
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_KHIONE, ONLY: RHOICE,ROI,HWA,ANMAX,PHI,
     &                                HWA,VCRSKM,GRAVT,EF,PJ,
     &                                ANMAXFRA,HF0
      USE INTERFACE_KHIONE, EX_ICEMASSEXCH => ICEMASSEXCHANGE_ICE2D
       IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER,INTENT(IN) :: NPOIN,NELEM,MAXPAR,NODE1(NELEM)
      INTEGER,INTENT(IN) :: NODE2(NELEM),NODE3(NELEM),NECODE(NELEM)
      INTEGER,INTENT(INOUT) :: ISBORDER(NPOIN),ICEREGION(NPOIN)
      INTEGER,INTENT(INOUT) :: KNP,NPARELM(MAXPAR),ICEORGP(MAXPAR)
      INTEGER,INTENT(INOUT) :: NSORT(MAXPAR),NPARSINEL(NELEM)
      INTEGER,INTENT(INOUT) :: NTOTALPARCELS,ICETYPEP(MAXPAR)
      DOUBLE PRECISION,INTENT(IN) :: U(NPOIN),V(NPOIN),H(NPOIN)
      DOUBLE PRECISION,INTENT(IN) :: XFEM(NPOIN),YFEM(NPOIN),AIRE(NELEM)
      DOUBLE PRECISION,INTENT(IN) :: TCR(NPOIN),VB(NPOIN),VZ(NPOIN)
      DOUBLE PRECISION,INTENT(IN) :: TINTVL,VBB(NPOIN)
      DOUBLE PRECISION,INTENT(IN) :: THETA0(NPOIN),CV(NPOIN)
      DOUBLE PRECISION,INTENT(IN) :: THETA1(NPOIN),BETA1(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: ANFEM(NPOIN),XP(MAXPAR)
      DOUBLE PRECISION, INTENT(INOUT) :: YP(MAXPAR),HPX(MAXPAR)
      DOUBLE PRECISION, INTENT(INOUT) :: THI0P(MAXPAR),THIPS(MAXPAR)
      DOUBLE PRECISION, INTENT(INOUT) :: HPY(MAXPAR),THIPF(MAXPAR)
      DOUBLE PRECISION, INTENT(INOUT) :: UPX(MAXPAR),UPY(MAXPAR)
      DOUBLE PRECISION, INTENT(INOUT) :: UM(MAXPAR),ANP(MAXPAR)
      DOUBLE PRECISION, INTENT(INOUT) :: PMS(MAXPAR),PMF(MAXPAR)
      DOUBLE PRECISION, INTENT(INOUT) :: UPX0(MAXPAR),UPY0(MAXPAR)
      DOUBLE PRECISION, INTENT(INOUT) :: DUDYDVDXT(MAXPAR),SIGXX(MAXPAR)
      DOUBLE PRECISION, INTENT(INOUT) :: THIP(MAXPAR),HYDROPR(MAXPAR)
      DOUBLE PRECISION, INTENT(INOUT) :: THIFEM(NPOIN),UM0(MAXPAR)
      DOUBLE PRECISION, INTENT(INOUT) :: SIGYY(MAXPAR),SIGXY(MAXPAR)
      DOUBLE PRECISION, INTENT(INOUT) :: PM(MAXPAR),DUDXT(MAXPAR)
      DOUBLE PRECISION, INTENT(INOUT) :: THIFEMF(NPOIN),DVDYT(MAXPAR)
      DOUBLE PRECISION, INTENT(INOUT) :: YP0(MAXPAR)
      DOUBLE PRECISION, INTENT(INOUT) :: AREAP(MAXPAR),XP0(MAXPAR)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
       INTEGER I,K,MJ,NIE,K1,K2,K3,NPS,KP,ICETYPEE(NELEM)
       DOUBLE PRECISION CVMIN,HMIN,VBAVE,VZAVE,VE_K0,
     &                  VE_Q,HYDRO_PR,VE_PR,DMS(NELEM),
     &                  DAS(NELEM),AIE(NELEM),AWE(NELEM),TSKIM0,
     &                  T1(NPOIN),T2(NPOIN),T3(NPOIN),DANP,DCP,DELTAHF,
     &                  DHFP,DUM,HFEMF,T1AVE,T2AVE,T3AVE,FME1(NELEM),
     &                  FME2(NELEM)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
        CVMIN = 1.0E-5
        HMIN = 1.0E-4

        DO 10 I = 1, NELEM
          DMS(I) = 0.0 ! DMS = ELEMENTAL CHANGE IN SURFACE ICE MASS
          DAS(I) = 0.0 ! DAS = ELEMENTAL CHANGE IN SURFACE ICE AREA
          AIE(I) = 0.0
          AWE(I) = 0.0 ! TOTAL OF OPEN WATER AREA OF ALL PARCELS IN ELEMENT
          ICETYPEE(I) = 0
 10    CONTINUE

      DO I = 1,NPOIN
         T1(I) = 0.0
         T2(I) = 0.0
         T3(I) = 0.0
      ENDDO

      DO 20 K = 1, KNP
        NIE = NPARELM(K)
        IF ( NIE.GE.1.AND.NIE.LE.NELEM ) THEN
          AIE(NIE) = AIE(NIE) + AREAP(K) * ANP(K)
          AWE(NIE) = AWE(NIE) + AREAP(K) * (1 - ANP(K))
          IF (ICETYPEP(K).EQ.1) THEN ! ICETYPEP = 1, STOPPED PARCEL, 0 = MOVING PARCEL
              ICETYPEE(NIE) = 1
          ENDIF
        END IF
 20	  CONTINUE

      DO 25 I = 1, NPOIN

        T1(I) = THETA1(I) * VBB(I) * TINTVL
        T2(I) = BETA1(I) * THIFEMF(I) * (1.0 - EF) * TINTVL
        T3(I) = THETA0(I) * VBB(I) * TINTVL

        IF (T1(I).GE.H(I)) THEN
           T1(I) = AMAX1(H(I),HMIN)
        END IF

        HFEMF = THIFEMF(I) * (1.0 - EF)
        IF (T2(I).GE.HFEMF) THEN
           T2(I) = HFEMF
        END IF

        IF (T3(I).GE.H(I)) THEN
           T3(I) = AMAX1(H(I),HMIN)
        END IF

        IF (CV(I).GT.CVMIN) THEN
          T1(I) = T1(I) * CV(I) * ANFEM(I)
          T3(I) = T3(I) * CV(I) * (1.0 - ANFEM(I))
        ELSE
          T1(I)= 0.0
          T3(I) = 0.0
        END IF
!        WRITE(*,'(10G12.4)') I,THETA0(I),VBB(I),TINTVL,CV(I),T3(I)
        T2(I) = T2(I) * ANFEM(I)

 25	  CONTINUE

      DO 30 I = 1, NELEM
!        IF(NONEL(I).EQ.0) GO TO 30
        IF (NECODE(I).GE.3.AND.NECODE(I).LE.5) GOTO 30
          K1 = NODE1(I)
          K2 = NODE2(I)
          K3 = NODE3(I)

          T1AVE = (T1(K1) + T1(K2) + T1(K3))/3.0
          T2AVE = (T2(K1) + T2(K2) + T2(K3))/3.0
          T3AVE = (T3(K1) + T3(K2) + T3(K3))/3.0
          VBAVE = (VB(K1) + VB(K2) + VB(K3)) / 3.0
          VZAVE = (VZ(K1) + VZ(K2) + VZ(K3)) / 3.0
          FME1(I) = (T1AVE - T2AVE) * AIRE(I)
          FME2(I) = T3AVE * AIRE(I)

          IF (FME1(I)+FME2(I).GT.0.0) THEN
              IF (ICEREGION(K1).LT.1) ICEREGION(K1) = 1
              IF (ICEREGION(K2).LT.1) ICEREGION(K2) = 1
              IF (ICEREGION(K3).LT.1) ICEREGION(K3) = 1
          END IF
 30	  CONTINUE

      DO 40 K = 1, KNP   ! MASS EXCHANGE FOR EXISTING PARCELS
          NIE=NPARELM(K)
          IF (NIE.EQ.0) GO TO 40
          NPS = NPARSINEL(NIE)
          DHFP  = 0.0
          DCP = 0.0
          IF (NPS.GE.1.AND.ICETYPEE(NIE).EQ.0) THEN
              IF (AIE(NIE).GT.0.0.AND.FME1(NIE).NE.0.0) THEN
                 DHFP = FME1(NIE) / AIE(NIE) / (1 - EF)
                 THIPF(K) = THIPF(K) + DHFP

                 DUM = RHOICE * DHFP * (1-EF) * ANP(K)
                 UM(K) = UM(K) + DUM
                 PMF(K) = PMF(K) + DUM * AREAP(K)

                 IF (THIPF(K).LT.0.0) THIPF(K) = 0.0
                 IF (UM(K).LT.0.0) UM(K) = 0.0
                 IF (PMF(K).LT.0.0) PMF(K) = 0.0
	             END IF

              IF (AWE(NIE).GT.0.0.AND.FME2(NIE).NE.0.0) THEN
                    DANP = FME2(NIE) * (1-ANP(K)) /
     &             (THIPS(K) + (1-EF) * THIPF(K)) / AWE(NIE)
                    ANP(K) = ANP(K) + DANP
                  DUM = RHOICE * (THIPS(K) + (1-EF) * THIPF(K)) * DANP
                  UM(K) = UM(K) + DUM
                  PMS(K) = THIPS(K) * ANP(K) * AREAP(K) * RHOICE
                  PMF(K) = THIPF(K)*(1.0-EF)* ANP(K) * AREAP(K) * RHOICE

                  IF (ANP(K).GT.ANMAXFRA) THEN
                      ANP(K) = ANMAXFRA
                      THIPS(K) = PMS(K) / (ANP(K) * AREAP(K) * RHOICE)
                      THIPF(K) = PMF(K)/((1.0-EF)* ANP(K) * AREAP(K)
     &                           *RHOICE)
                  END IF
              END IF
          ENDIF
 40	  CONTINUE

      MJ = 0

      DO 50 I = 1, NELEM
!        IF(NONEL(I).EQ.0) GO TO 50
        IF (NECODE(I).GE.3.AND.NECODE(I).LE.5) GOTO 50
        IF ((FME1(I)+FME2(I)).LE.1.0E-5) GO TO 50
             K1 = NODE1(I)
             K2 = NODE2(I)
             K3 = NODE3(I)
        IF (ISBORDER(K1).GT.0.AND.ISBORDER(K2).GT.0
     &      .AND.ISBORDER(K3).GT.0.AND.(FME1(I)+FME2(I)).GT.0.) THEN
             DELTAHF = (FME1(I) + FME2(I)) / AIRE(I) / (1.0 - EF)
             THIFEMF(K1) = THIFEMF(K1) + DELTAHF
             THIFEMF(K2) = THIFEMF(K2) + DELTAHF
             THIFEMF(K3) = THIFEMF(K3) + DELTAHF
             THIFEM(K1) = THIFEM(K1) + DELTAHF
             THIFEM(K2) = THIFEM(K2) + DELTAHF
             THIFEM(K3) = THIFEM(K3) + DELTAHF
        ELSE
           NPS = NPARSINEL(I)

           IF ( NPS.EQ.0.AND.(FME1(I)+FME2(I)).GT.0.0) THEN
                KP=KNP+1
                KNP=KP
                IF (KNP.GT.MAXPAR) THEN
                    WRITE(*,*) 'TOTAL PARCEL NUMBER EXCEEDS MAXPAR!'
                    STOP
                ENDIF
!                WRITE(*,*) 'FME',FME1(I),FME2(I)
                NSORT(KP)=KP
                AREAP(KP) = AIRE(I)
                PMF(KP) = RHOICE * (FME1(I) + FME2(I))

                THIPF(KP) = HF0
                PMS(KP) = 0.00
                THIPS(KP)= 0.00
                THI0P(KP) = THIPS(KP) + (1-EF) * THIPF(KP)
                THIP(KP) = THI0P(KP)
                ANP(KP) = PMF(KP)/(THIPF(KP)*(1-EF))/RHOICE/AREAP(KP)
                IF ( ANP(KP).GT.ANMAXFRA ) THEN
                   ANP(KP) = ANMAXFRA
                   THIPF(KP) = PMF(KP)/ANP(KP)/ RHOICE /AREAP(KP)/(1-EF)
                ENDIF

                UM(KP) = RHOICE*(THIPS(KP) + (1-EF)*THIPF(KP))*ANP(KP)
                UM0(KP)=UM(KP)
                UPX0(KP)=(U(K1)+U(K2)+U(K3))/3.0
                UPY0(KP)=(V(K1)+V(K2)+V(K3))/3.0
                UPX(KP)=UPX0(KP)  ! INITIAL PARCEL VELOCITES
                UPY(KP)=UPY0(KP)
                XP0(KP)=(XFEM(K1)+XFEM(K2)+XFEM(K3))/3.0
                YP0(KP)=(YFEM(K1)+YFEM(K2)+YFEM(K3))/3.0
                XP(KP)=XP0(KP)  ! INITIAL PARCEL POSITIONS
                YP(KP)=YP0(KP)
                HPX(KP)=SQRT(AIRE(I))  ! PARCEL SIZE ABOUT ELEMENT SIZE
                HPY(KP)=HPX(KP)
                ICEORGP(KP) = 1   ! THERMALLY CREATED PARCEL
                NPARELM(KP)=I
  !C	STRESS INFORMATION, NOT DONE FOR MASS EXCHANGE PARCEL CREATION, CA .NE. TO 1 THOUGH
                DUDXT(KP) = 0.
                DVDYT(KP) = 0.
                DUDYDVDXT(KP) = 0.
                VE_K0 = 1.0 - SIN(PHI)
                VE_Q  = (ANP(KP)/ANMAXFRA)**PJ
                HYDRO_PR = 0.5*(1.0-ROI)*RHOICE*GRAVT*THIP(KP)*VE_Q
                HYDROPR(KP) = HYDRO_PR
                VE_PR = VE_K0 * HYDRO_PR
                SIGXX(KP) = - VE_PR
                SIGYY(KP) = - VE_PR
                SIGXY(KP) = 0.0
                ICETYPEP(KP) = 0
                MJ = MJ + 1
                
               IF (ICEREGION(K1).LT.1) ICEREGION(K1) = 1
               IF (ICEREGION(K2).LT.1) ICEREGION(K2) = 1
               IF (ICEREGION(K3).LT.1) ICEREGION(K3) = 1

           END IF
        END IF
  50	 CONTINUE

      IF (MJ > 0) THEN
          NTOTALPARCELS = NTOTALPARCELS + MJ
      END IF

      RETURN
      END SUBROUTINE ICEMASSEXCHANGE_ICE2D
