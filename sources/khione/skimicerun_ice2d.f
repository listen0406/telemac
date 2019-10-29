!                   ***************************
                    SUBROUTINE SKIMICERUN_ICE2D
!                   ***************************
!
     &( U,V,H, AWE, ANFEM,TW, NPOIN,NELEM,NELMAX, IKLE,X,Y,AIRE,
     &  VB,VZ,TCR, XP,YP,SHPP,TAGP,CLSP,ELTP, NP,NP_MAX,NTAG,
     &  AREAP,ANP, UM,UM0, UPX,UPY,UPX0,UPY0, HPX,HPY,
     &  THIP,THIPS,THIPF,THI0P, PMS,PMF,PM, EP,
     &  DUDXT,DVDYT, DUDYDVDXT,SIGXX,SIGYY,SIGXY,
     &  HYDROPR, NPARELM,NPARSINEL )
!
!***********************************************************************
! KHIONE
!***********************************************************************
!
!brief    Create new ice particles in open water when necessary.
!+    Criteria for the apparition of ice particle if the same as
!+      for static ice cover (based on buoyancy, turbulence, heat flux).
!
!history  F. HUANG (CLARKSON U.)
!+        20/06/2018
!+        V7P3
!+    Initial developments of RICE2D under research collaboration with
!+    EDF R&D (R.ATA) and HR Wallingford (S.E.Bourban)
!
!history  R.ATA (EDF-R&D), S.E.BOURBAN (HRW)
!+        18/12/2018
!+        V8P1
!+   Re-work and clean-up for integration within KHIONE
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| AT             |-->| CURRENT TIME IN SECONDS
!| LT             |-->| CURRENT NUMBER OF OF TIME STEP
!| NPOIN          |-->| NUMBER OF NODES
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF, ONLY : IPID,NCSIZE, OV
      USE DECLARATIONS_SPECIAL, ONLY: LU
      USE INTERFACE_PARALLEL, ONLY : P_IMAX,P_ISUM
!
      USE DECLARATIONS_KHIONE, ONLY : RHOICE,ROI,ANFEM0,PHI,
     &  THIFEM0,VCRSKM,GRAVT,EF,PJ,ANMAX,XGMIN,YGMIN,
     &  IT1,IT2
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER,          INTENT(IN)    :: NPOIN,NELEM,NELMAX
      INTEGER,          INTENT(IN)    :: IKLE(NELMAX,3)
      DOUBLE PRECISION, INTENT(IN)    :: X(NPOIN),Y(NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: AIRE(NELEM)
      DOUBLE PRECISION, INTENT(IN)    :: U(NPOIN),V(NPOIN),H(NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: ANFEM(NPOIN),TW(NPOIN)
!
      INTEGER         , INTENT(INOUT) :: NPARSINEL(NELEM)
!
      DOUBLE PRECISION, INTENT(INOUT) :: AWE(NELEM)
      DOUBLE PRECISION, INTENT(IN)    :: VB(NPOIN),VZ(NPOIN),TCR(NPOIN)
!
      INTEGER         , INTENT(IN)    :: NP_MAX
      INTEGER         , INTENT(INOUT) :: NP,NTAG
      INTEGER, INTENT(INOUT)          :: TAGP(NP_MAX),CLSP(NP_MAX)
      INTEGER, INTENT(INOUT)          :: ELTP(NP_MAX)
      DOUBLE PRECISION, INTENT(INOUT) :: XP(NP_MAX),YP(NP_MAX)
      DOUBLE PRECISION, INTENT(INOUT) :: SHPP(3,NP_MAX)
!
      INTEGER         , INTENT(INOUT) :: NPARELM(NP_MAX)
      DOUBLE PRECISION, INTENT(INOUT) :: AREAP(NP_MAX), ANP(NP_MAX)
      DOUBLE PRECISION, INTENT(INOUT) :: UPX(NP_MAX),UPY(NP_MAX)
      DOUBLE PRECISION, INTENT(INOUT) :: UPX0(NP_MAX),UPY0(NP_MAX)
      DOUBLE PRECISION, INTENT(INOUT) :: UM(NP_MAX),UM0(NP_MAX)
      DOUBLE PRECISION, INTENT(INOUT) :: HPX(NP_MAX),HPY(NP_MAX)
      DOUBLE PRECISION, INTENT(INOUT) :: THIP(NP_MAX),THI0P(NP_MAX)
      DOUBLE PRECISION, INTENT(INOUT) :: THIPS(NP_MAX),THIPF(NP_MAX)
      DOUBLE PRECISION, INTENT(INOUT) :: PMS(NP_MAX),PMF(NP_MAX)
      DOUBLE PRECISION, INTENT(INOUT) :: EP(NP_MAX),PM(NP_MAX)
      DOUBLE PRECISION, INTENT(INOUT) :: DUDXT(NP_MAX),DVDYT(NP_MAX)
      DOUBLE PRECISION, INTENT(INOUT) :: DUDYDVDXT(NP_MAX)
      DOUBLE PRECISION, INTENT(INOUT) :: SIGXX(NP_MAX),SIGYY(NP_MAX)
      DOUBLE PRECISION, INTENT(INOUT) :: SIGXY(NP_MAX),HYDROPR(NP_MAX)
!x     INTEGER,INTENT(IN) :: NECODE(NELEM)
!       INTEGER,INTENT(INOUT) :: ISBORDER(NPOIN),ICEREGION(NPOIN),
!     &                          KNP,NPARELM(MAXPAR),ICEORGP(MAXPAR),
!     &                          NSORT(MAXPAR),NPARSINEL(NELEM),
!     &                          ICETYPEP(MAXPAR),NTOTALPARCELS

!     & HPX(MAXPAR),HPY(MAXPAR),EP(MAXPAR),
!     & UM(MAXPAR),ANP(MAXPAR),THI0P(MAXPAR),THIPS(MAXPAR),THIPF(MAXPAR),
!     & PMS(MAXPAR),PMF(MAXPAR),AREAP(MAXPAR),XP0(MAXPAR),YP0(MAXPAR),
!     & PM(MAXPAR),DUDXT(MAXPAR),DVDYT(MAXPAR),
!     & DUDYDVDXT(MAXPAR),SIGXX(MAXPAR),SIGYY(MAXPAR),SIGXY(MAXPAR),
!     & THIP(MAXPAR),HYDROPR(MAXPAR),UM0(MAXPAR)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,K,IEL, MJ,NIE, N1,N2,N3, NPS, JPID,NPP,ITAG
!x      ICETYPEE(NELEM)
      DOUBLE PRECISION WSAVE,HTAVE,TWAVE,TCRAVE,VBAVE,VZAVE,UAVE,VAVE,
     &   VE_K0,VE_Q,HYDRO_PR,VE_PR,DDAI,ANAVE,DDMI, HMIN
!
      HMIN = 1.D-3
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!      DO I = 1,NELEM
!        DMS(I) = 0.0 ! DMS = ELEMENTAL CHANGE IN SURFACE ICE MASS
!        DAS(I) = 0.0 ! DAS = ELEMENTAL CHANGE IN SURFACE ICE AREA
!        AIE(I) = 0.0
!        AWE(I) = 0.0 ! TOTAL OF OPEN WATER AREA OF ALL PARCELS IN ELEMENT
!        ICETYPEE(I) = 0
!      ENDDO
!      CALL OV( 'X=0     ', X=DMS, DIM1=NELEM )
!      CALL OV( 'X=0     ', X=DAS, DIM1=NELEM )
      CALL OV( 'X=0     ', X=AWE, DIM1=NELEM )
!
!-----------------------------------------------------------------------
!
!     CUMULATE ALL PARTS CONTRIBUTION TO THE ELEMENT COVERED AREA
!
      DO K = 1,NP
        NIE = ELTP(K)
        !IF ( NIE.GE.1.AND.NIE.LE.NELEM ) THEN
        !AIE(NIE) = AIE(NIE) + AREAP(K) * ANP(K)
        AWE(NIE) = AWE(NIE) + AREAP(K) * ( 1.D0 - ANP(K) )
        !IF (ICETYPEP(K).EQ.1) ICETYPEE(NIE) = 1
        !END IF         ! ICETYPEP = 1, STOPPED PARCEL, 0 = MOVING PARCEL
      ENDDO
!
!-----------------------------------------------------------------------
!
!     CREATE A NEW PARTICLE WHERE NECESSARY
!
      MJ = 0
      DO IEL = 1, NELEM
!      	SKIP ELEMENTS ALONG INFLOW AND OUTFLOW BOUNDARY
!        IF (NECODE(I).GE.3.AND.NECODE(I).LE.5) GOTO 60
        N1 = IKLE(IEL,1)
        N2 = IKLE(IEL,2)
        N3 = IKLE(IEL,3)
!       SKIP BORDER ELEMENT
!        IF( ISBORDER(N1).GT.0.AND.ISBORDER(N2).GT.0
!     &      .AND.ISBORDER(N3).GT.0 ) CYCLE
!
!      	NO PARCEL CAN BE CREATED ON DRY LAND
!        HTW1 = H(N1)
!        HTW2 = H(N2)
!        HTW3 = H(N3)
!        IF(HTW1.LT.0.0.AND.HTW2.LT.0.0.AND.HTW3.LT.0.0) GO TO 60
        HTAVE = ( H(N1)+H(N2)+H(N3) )/3.D0
        IF( HTAVE.LT.HMIN ) CYCLE
!
!       AVERAGE QUANTITIES
        TWAVE = ( TW(N1) + TW(N2) + TW(N3) ) / 3.D0
        TCRAVE = ( TCR(N1) + TCR(N2) + TCR(N3) ) / 3.D0
        VBAVE = ( VB(N1) + VB(N2) + VB(N3) ) / 3.D0
        VZAVE = ( VZ(N1) + VZ(N2) + VZ(N3) ) / 3.D0
        ANAVE = ( ANFEM(N1) + ANFEM(N2) + ANFEM(N3) ) / 3.D0
        UAVE = ( U(N1) + U(N2) + U(N3) ) / 3.D0
        VAVE = ( V(N1) + V(N2) + V(N3) ) / 3.D0
        WSAVE = SQRT( UAVE*UAVE + VAVE*VAVE )
!
!       DEFINE SKIM ICE REGION ( =2 )
!        IF(ICEREGION(N1).EQ.2) ICEREGION(N1) = 0
!        IF(ICEREGION(N2).EQ.2) ICEREGION(N2) = 0
!        IF(ICEREGION(N3).EQ.2) ICEREGION(N3) = 0
!        IF (TCR(N1).LT.0.0.AND.VB(N1).GT.1.1*VZ(N1).AND.WS(N1).LT.VCRSKM
!     & .AND.TCR(N2).LT.0.0.AND.VB(N2).GT.1.1*VZ(N2).AND.WS(N2).LT.VCRSKM
!     & .AND.TCR(N3).LT.0.0.AND.VB(N3).GT.1.1*VZ(N3).AND.WS(N3).LT.VCRSKM
!     &  ) THEN
        IF( TCRAVE.LT.0.D0 .AND. VBAVE.GT.1.1D0*VZAVE
     &     .AND. WSAVE.LT.VCRSKM ) THEN
!   	      IF( ICEREGION(N1).LE.1 ) ICEREGION(N1) = 2
!	         IF( ICEREGION(N2).LE.1 ) ICEREGION(N2) = 2
!	         IF( ICEREGION(N3).LE.1 ) ICEREGION(N3) = 2

          NPS = NPARSINEL(IEL)
          IF( NPS.EQ.0 ) THEN
!           NO PARTICLE IN CURRENT ELEMENT => CREATE ONE
            NP = NP + 1
            MJ = MJ + 1
!           LOCALY CHECK AGAINST NUMBER OF PARCELS POSSIBLE
            IF( NP.GT.NP_MAX ) THEN
              WRITE(LU,32) NPP,NP_MAX
              CALL PLANTE(1)
              STOP
            ENDIF
!            NSORT(NP) = NP
!           INITIAL PARTICLE VELOCITIES = FLOW VELOCITY
            UPX0(NP) = UAVE
            UPY0(NP) = VAVE
            UPX(NP) = UPX0(NP)
            UPY(NP) = UPY0(NP)
!           INITIAL PARTICLE POSITION = ELEMENT BARYCENTRE
            XP(NP) = ( X(N1)+X(N2)+X(N3) )/3.D0
            YP(NP) = ( Y(N1)+Y(N2)+Y(N3) )/3.D0
!            XP0(NP) = XP(NP)
!            YP0(NP) = YP(NP)
            SHPP(1,NP) = 1.D0 / 3.D0
            SHPP(2,NP) = 1.D0 / 3.D0
            SHPP(3,NP) = 1.D0 / 3.D0
!           TEMPORARY TAG
            ELTP(NP) = IEL
            TAGP(NP) = 0
!           INITIAL PARTICLE CONCENTRATION = USER DEFINED (=1.D0)
            ANP(NP) = ANFEM0
            EP(NP) = 1.D0 - ANP(NP)
!           INITIAL PARTICLE THICKNESS = USER DEFINED
            THIPS(NP) = THIFEM0    ! INITIAL PARCEL IS ALL SOLID
            THIPF(NP) = 0.D0       ! INITIAL PARCEL HAS NO FRAZIL
            THI0P(NP) = THIPS(NP)
            THIP(NP) = THI0P(NP)
!           INITIAL PARTICLE MASS/M2 = RHO*AN*THICKNESS
            UM(NP) = RHOICE * ANP(NP) * THI0P(NP)
            UM0(NP) = UM(NP)
!           INITIAL PARTICLE SIZES BASED ON TOTAL TRIANGLE AREA
            HPX(NP) = SQRT( AIRE(IEL) )
            HPY(NP) = HPX(NP)
            AREAP(NP) = AIRE(IEL)
!           TOTAL MASS OF PARTICLE = RHO*AN*THICKNESS*AREAP
            PMS(NP) = UM(NP) * AREAP(NP)
            PMF(NP) = 0.D0
            PM(NP) = PMS(NP) + PMF(NP)
!
!x           ICEORGP(NP) = 1
            NPARELM(NP) = IEL
!           STRESS INFORMATION
            DUDXT(NP) = 0.
            DVDYT(NP) = 0.
            DUDYDVDXT(NP) = 0.
            VE_K0 = 1.D0 - SIN(PHI)
            VE_Q  = ( ANP(NP)/ANFEM0 )**PJ
            HYDRO_PR = 0.5D0*( 1.D0-ROI )*RHOICE*GRAVT*THIP(NP)*VE_Q
            HYDROPR(NP) = HYDRO_PR
            VE_PR = VE_K0 * HYDRO_PR
            SIGXX(NP) = - VE_PR
            SIGYY(NP) = - VE_PR
            SIGXY(NP) = 0.D0
!            ICETYPEP(NP) = 0
          ENDIF

!          IF (NPS.GT.0.AND.ANAVE.LT.ANFEM0) THEN
!            DAS(IEL) = AIRE(IEL) * (ANFEM0 - ANAVE)
!        		  DMS(IEL) = DAS(IEL) * THIFEM0 * RHOICE  ! TOTAL SKIM ICE MASS
!          ENDIF                               ! PRODUCED IN CURRENT ELEMENT
		   		                                 ! THIFEM0 = 0.001 (HI0)
        ENDIF                                 ! ANFEM0 = 1.0 (*.PAR)
      ENDDO
!
!      IF (MJ > 0) THEN
!        NTOTALPARCELS = NTOTALPARCELS + MJ
!      END IF
!
      NPP = NP
      IF( NCSIZE.GT.1 ) THEN
        NPP = P_ISUM( NPP )
!
!       CHECK AGAINST NUMBER OF PARCELS POSSIBLE
        IF( NPP.GT.NP_MAX ) THEN
          WRITE(LU,32) NPP,NP_MAX
 32     FORMAT(1X,'SKIM-ICE:',/,
     &    1X,'     REQUIRED NUMBER OF ICE PARTS (',I8,')',/,
     &    1X,'     LARGER THAN THE MAXIMUM NUMBER OF ICE PARTS',/,
     &    1X,'     POSSIBLE (',I8,')',/,
     &    1X,'     INCREASE THE MAXIMUM OR REDUCE YOUR DENSITY.')
          CALL PLANTE(1)
          STOP
        ENDIF
!
!       ALLOCATING UNIQUE TAG NUMBERS FOR EACH PROCESSOR
        NPP = NP - MJ
        DO JPID = 1,NCSIZE
          IF( JPID.EQ.IPID ) THEN
            NPP = NPP + MJ
            ITAG = NPP
          ENDIF
          NPP = P_IMAX( NPP )
        ENDDO
        ITAG = ITAG - MJ
      ELSE
        ITAG = 0
      ENDIF
!
      IF( MJ.GT.0 ) THEN
        DO K = 1,MJ
          TAGP(NP-MJ+K) = NTAG + ITAG + K  ! /!\ DOUBLE CHECK TAGGING
        ENDDO
      ENDIF
!
!-----------------------------------------------------------------------
!
!     AGGREGGATE SMALL PARTICLES TOGETHER - SEE SOMEWHERE ELSE
!
!      DO K = 1, KNP      ! ADD NEW SKIM ICE TO ALL EXISTING PARCELS
!        NIE=NPARELM(K)
!
!        IF (NIE.LE.0) GO TO 70
!        NPS = NPARSINEL(NIE)
!!           REQUIRED DMS > 1E-5, WATCH AWE HERE
!!	          IF NO PARCELS PREVIOUSLY, AWE SHOULD BE 0
!          IF (NPS.GE.1.AND.AWE(NIE).GT.0.0.AND.DMS(NIE).GT.1E-5.
!     &    	  AND.ICETYPEE(NIE).EQ.0.AND.ICEREGION(NODE1(NIE)).EQ.2.
!     &        AND.ICEREGION(NODE2(NIE)).EQ.2.AND.ICEREGION(NODE3(NIE)).
!     &        EQ.2.AND.ANP(K).LT.ANFEM0) THEN
!              AREAP(K) = (PMS(K) + PMF(K)) /
!     &              (RHOICE * (THIPS(K) + (1-EF) * THIPF(K)) * ANP(K) )
!              DDMI = AREAP(K) * (1.0 - ANP(K)) * DMS(NIE) / AWE(NIE) !(7.5A)
!!	      IF (DDMI.LT.0.0) THEN  ! MONITOR HERE ***
!!	          WRITE(*,*)'DDMI < 0 (NOT RIGHT)', DDMI
!!	          DDMI = 0.0
!!           STOP
!!	      END IF
!           DDAI = DDMI / ( THIFEM0 * RHOICE)  ! PARCEL ICE AREA CHANGE (7.5B)
!           PMS(K) = PMS(K) + DDMI  ! NEW SKIM ICE MASS ENTIRELY SURFACE ICE
!           IF (AREAP(K)*(1 - ANP(K)).LT.DDAI) THEN
!             AREAP(K) = AREAP(K) * ANP(K) + DDAI  ! PARCEL AREA WILL RISE
!           END IF
!           ANP(K) = ANFEM0
!           THIPS(K) = PMS(K) / RHOICE / AREAP(K) / ANP(K)
!           THIPF(K) = PMF(K) / RHOICE / AREAP(K) / ANP(K) / (1 - EF)
!           UM(K) = (PMS(K) + PMF(K)) / AREAP(K)
!           UM0(K) = UM(K)
!           HPX(K) = SQRT(AREAP(K))
!           HPY(K) = HPX(K)
!         ENDIF
!      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE SKIMICERUN_ICE2D
