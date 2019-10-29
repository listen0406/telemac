!                  ********************************
                   SUBROUTINE ICEMASSEXCHANGE_ICE2D
!                  ********************************
     &(NPOIN,U,V,H,TCR,VZ,VB,ANFEM,CV,TINTVL,NODE1,NODE2,
     & NODE3,AIRE,MAXPAR,UM0,XP0,YP0,UPX0,UPY0,UM,NSORT,
     & NELEM,ICEREGION,KNP,XP,YP,UPX,UPY,NPARELM,ANP,THIP,HPX,HPY,AREAP
     & ,PMS,PMF,PM,THIPS,THIPF,THI0P,ICETYPEP,ICEORGP,DUDXT,DVDYT,
     & DUDYDVDXT,SIGXX,SIGYY,SIGXY,HYDROPR,NTOTALPARCELS,
     & XFEM,YFEM,ISBORDER,NECODE,NPARSINEL,VBB,THETA0,THETA1,
     & BETA1,THIFEMF,THIFEM,ITE1,WTE1,WTE2,WTE3,WTE4,
     & WT1,WT2,WT3)
!
!***********************************************************************
! TELEMAC2D   V8P0                                   19/12/2018
!***********************************************************************
!
!brief    COMPUTE ICE MASS EXCHANGE  BETWEEN THE SURFACE LAYER 
!                       AND SUSPENDED LAYER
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
      USE BIEF 
      USE DECLARATIONS_KHIONE, ONLY: RHOICE,ROI,HWA,PHI,
     &                               GRAVT,EF,PJ,
     &                               ANMAXFRA,HF0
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
      TYPE(BIEF_OBJ), INTENT(INOUT) :: ITE1,WTE1,WTE2,WTE3,WTE4
      TYPE(BIEF_OBJ), INTENT(INOUT) :: WT1,WT2,WT3
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
       INTEGER I,K,MJ,NIE,K1,K2,K3,NPS,KP
!      ICETYPEE REPLACED by ==> ITE1
       DOUBLE PRECISION CVMIN,HMIN,VBAVE,VZAVE,VE_K0,
     &                  VE_Q,HYDRO_PR,VE_PR,
     &                  DANP,DCP,DELTAHF,
     &                  DHFP,DUM,HFEMF,T1AVE,T2AVE,T3AVE
!
!     DMS DAS REMOVED (CAUSE NOT USED)
!     AIE REPLACED BY ==> WTE1%R
!     AWE REPLACED BY ==> WTE2%R
!     FME1 REPLACED BY ==> WTE3%R
!     FME2 REPLACED BY ==> WTE4%R
!     T1   REPLACED BY ==> WT1%R
!     T2   REPLACED BY ==> WT2%R
!     T3   REPLACED BY ==> WT3%R
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
        CVMIN = 1.0E-5
        HMIN = 1.0E-4

      DO 10 I = 1, NELEM
        WTE1%R(I) = 0.0
        WTE2%R(I) = 0.0 ! TOTAL OF OPEN WATER AREA OF ALL PARCELS IN ELEMENT
        ITE1%I(I) = 0
        WTE3%R(I)=0.D0
        WTE4%R(I)=0.D0
10    CONTINUE

      DO I = 1,NPOIN
        WT1%R(I) = 0.0
        WT2%R(I) = 0.0
        WT3%R(I) = 0.0
      ENDDO

      DO 20 K = 1, KNP
        NIE = NPARELM(K)
        IF ( NIE.GE.1.AND.NIE.LE.NELEM ) THEN
          WTE1%R(NIE) = WTE1%R(NIE) + AREAP(K) * ANP(K)
          WTE2%R(NIE) = WTE2%R(NIE) + AREAP(K) * (1 - ANP(K))
          IF (ICETYPEP(K).EQ.1) THEN ! ICETYPEP = 1, STOPPED PARCEL, 0 = MOVING PARCEL
            ITE1%I(NIE) = 1
          ENDIF
        END IF
20    CONTINUE

      DO 25 I = 1, NPOIN

        WT1%R(I) = THETA1(I) * VBB(I) * TINTVL
        WT2%R(I) = BETA1(I) * THIFEMF(I) * (1.0 - EF) * TINTVL
        WT3%R(I) = THETA0(I) * VBB(I) * TINTVL

        IF (WT1%R(I).GE.H(I)) THEN
           WT1%R(I) = AMAX1(H(I),HMIN)
        END IF

        HFEMF = THIFEMF(I) * (1.0 - EF)
        IF (WT2%R(I).GE.HFEMF) THEN
           WT2%R(I) = HFEMF
        END IF

        IF (WT3%R(I).GE.H(I)) THEN
           WT3%R(I) = AMAX1(H(I),HMIN)
        END IF

        IF (CV(I).GT.CVMIN) THEN
          WT1%R(I) = WT1%R(I) * CV(I) * ANFEM(I)
          WT3%R(I) = WT3%R(I) * CV(I) * (1.0 - ANFEM(I))
        ELSE
          WT1%R(I)= 0.0
          WT3%R(I) = 0.0
        END IF
!        WRITE(*,'(10G12.4)') I,THETA0(I),VBB(I),TINTVL,CV(I),WT3%R(I)
        WT2%R(I) = WT2%R(I) * ANFEM(I)

25     CONTINUE

      DO 30 I = 1, NELEM
!        IF(NONEL(I).EQ.0) GO TO 30
        IF (NECODE(I).GE.3.AND.NECODE(I).LE.5) GOTO 30
          K1 = NODE1(I)
          K2 = NODE2(I)
          K3 = NODE3(I)

          T1AVE = (WT1%R(K1) + WT1%R(K2) + WT1%R(K3))/3.0
          T2AVE = (WT2%R(K1) + WT2%R(K2) + WT2%R(K3))/3.0
          T3AVE = (WT3%R(K1) + WT3%R(K2) + WT3%R(K3))/3.0
          VBAVE = (VB(K1) + VB(K2) + VB(K3)) / 3.0
          VZAVE = (VZ(K1) + VZ(K2) + VZ(K3)) / 3.0
          WTE3%R(I) = (T1AVE - T2AVE) * AIRE(I)
          WTE4%R(I) = T3AVE * AIRE(I)

          IF (WTE3%R(I)+WTE4%R(I).GT.0.0) THEN
              IF (ICEREGION(K1).LT.1) ICEREGION(K1) = 1
              IF (ICEREGION(K2).LT.1) ICEREGION(K2) = 1
              IF (ICEREGION(K3).LT.1) ICEREGION(K3) = 1
          END IF
30     CONTINUE

      DO 40 K = 1, KNP   ! MASS EXCHANGE FOR EXISTING PARCELS
          NIE=NPARELM(K)
          IF (NIE.EQ.0) GO TO 40
          NPS = NPARSINEL(NIE)
          DHFP  = 0.0
          DCP = 0.0
          IF (NPS.GE.1.AND.ITE1%I(NIE).EQ.0) THEN
              IF (WTE1%R(NIE).GT.0.0.AND.WTE3%R(NIE).NE.0.0) THEN
                 DHFP = WTE3%R(NIE) / WTE1%R(NIE) / (1 - EF)
                 THIPF(K) = THIPF(K) + DHFP

                 DUM = RHOICE * DHFP * (1-EF) * ANP(K)
                 UM(K) = UM(K) + DUM
                 PMF(K) = PMF(K) + DUM * AREAP(K)

                 IF (THIPF(K).LT.0.0) THIPF(K) = 0.0
                 IF (UM(K).LT.0.0) UM(K) = 0.0
                 IF (PMF(K).LT.0.0) PMF(K) = 0.0
               END IF

              IF (WTE2%R(NIE).GT.0.0.AND.WTE4%R(NIE).NE.0.0) THEN
                    DANP = WTE4%R(NIE) * (1-ANP(K)) /
     &             (THIPS(K) + (1-EF) * THIPF(K)) / WTE2%R(NIE)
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
40     CONTINUE

      MJ = 0

      DO 50 I = 1, NELEM
!        IF(NONEL(I).EQ.0) GO TO 50
        IF (NECODE(I).GE.3.AND.NECODE(I).LE.5) GOTO 50
        IF ((WTE3%R(I)+WTE4%R(I)).LE.1.0E-5) GO TO 50
             K1 = NODE1(I)
             K2 = NODE2(I)
             K3 = NODE3(I)
        IF (ISBORDER(K1).GT.0.AND.ISBORDER(K2).GT.0
     &      .AND.ISBORDER(K3).GT.0.AND.(WTE3%R(I)+WTE4%R(I)).GT.0.) THEN
             DELTAHF = (WTE3%R(I) + WTE4%R(I)) / AIRE(I) / (1.0 - EF)
             THIFEMF(K1) = THIFEMF(K1) + DELTAHF
             THIFEMF(K2) = THIFEMF(K2) + DELTAHF
             THIFEMF(K3) = THIFEMF(K3) + DELTAHF
             THIFEM(K1) = THIFEM(K1) + DELTAHF
             THIFEM(K2) = THIFEM(K2) + DELTAHF
             THIFEM(K3) = THIFEM(K3) + DELTAHF
        ELSE
           NPS = NPARSINEL(I)

           IF ( NPS.EQ.0.AND.(WTE3%R(I)+WTE4%R(I)).GT.0.0) THEN
                KP=KNP+1
                KNP=KP
                IF (KNP.GT.MAXPAR) THEN
                    WRITE(*,*) 'TOTAL PARCEL NUMBER EXCEEDS MAXPAR!'
                    STOP
                ENDIF
!                WRITE(*,*) 'FME',WTE3%R(I),WTE4%R(I)
                NSORT(KP)=KP
                AREAP(KP) = AIRE(I)
                PMF(KP) = RHOICE * (WTE3%R(I) + WTE4%R(I))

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
50     CONTINUE

      IF (MJ > 0) THEN
          NTOTALPARCELS = NTOTALPARCELS + MJ
      END IF

      RETURN
      END SUBROUTINE ICEMASSEXCHANGE_ICE2D
