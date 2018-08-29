!                    ************************
                       SUBROUTINE CLOG_ICE2D
!                    ************************
!
     &(NS,DELTATH,FCV,FT,H,U,V,NBOR,LITBOR,KSORT,NPTFR,ATL)
!
!
!***********************************************************************
! KHIONE                                                          V8P0
!***********************************************************************
!
!brief    
!+
!history  S.E.BOURBAN (HRW)
!+        14/06/2017
!+        V7P3
!+  
!+    
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| ATL            |<--| 
!| DELTATH        |<--| 
!| FCV            |<--| 
!| FT             |<--| 
!| H              |<--| WATER DEPTH 
!| KSORT          |<--| 
!| LITBOR         |<--| 
!| NPTFR          |<--| NUMBER OF BOUNDARY NODES
!| NS             |<--| NUMBER OF TOTAL MESH NODES
!| U              |<--| U VELOCITY
!| V              |<--| V VELOCITY
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_KHIONE, ONLY : CV0,AF
      USE DECLARATIONS_ICE2D,  ONLY : FRVM0,FRVM1,WFV0,WFV1,WFT0,WFT1,
     &                                NCLOG,ICLG,EF0,RHOICE,LIFCG,
     &                                HBAR
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NS
      INTEGER, INTENT(IN) :: KSORT,NPTFR
      INTEGER, INTENT(IN) :: LITBOR(NPTFR),NBOR(NPTFR)
      TYPE(BIEF_OBJ), INTENT(IN)    :: FCV,FT,H,U,V
      DOUBLE PRECISION, INTENT(IN)  :: DELTATH,ATL
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER NV,NT,NBC,NB,NCK,I
      DOUBLE PRECISION  ANG,THETA,D1,D2,
      DOUBLE PRECISION  DW,DW0,QCV,RV0,RT0,PI,SUMCV,SUMCV0,SUMQX,SUMQY,
      DOUBLE PRECISION  AVGCV,AVGQX,AVGQY,DV,AVGCV0,MFVB,MFVT,MFTB,MFTT,
      DOUBLE PRECISION  MFBAR,MFGRID
      DOUBLE PRECISION RAT,LBAR,TAW,AW,RV1,RT1,ANG1,MASS0
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      PI  = 4.D0*ATAN(1.D0)
!      EF0 = 0.67  ! frazil porosity
!      THETA = 55.0   ! accumulation angle
      THETA = 35.0  ! theta
      ANG = THETA/180.0*PI ! theta
!      ANG1 = thetay/180.0*PI
      DW0 = 0.06     ! center to center
      D1 = 0.01      ! diameter of vertical bars
      D2 = 0.0     ! diameter of transverse bars
!      HBAR = 2.0     ! submerged depth
      LBAR = 150.0     ! length of transverse bars
      RV0 = D1*COS(ANG)       ! initial frazil radius vertical
      RT0 = D2*COS(ANG)       ! initial frazil radius transverse
      NV = 2500
      NT = 0    ! number of transverse bars
!      AF = 1.0  ! deposition coefficient
      RAT = 2.0*SIN(ANG)*SIN(ANG)*AF*(1-EF0)/ANG
      NBC = 7  ! NUMBER OF NODES
      NCK = 2800 ! INDICATOR
!
      IF (NCLOG.EQ.0.AND.FCV%R(NCK).GT.CV0.AND.FT%R(NCK).LT.0.0) THEN
        WFV0 = 2.0*RV0*SIN(ANG)   ! INITIAL WIDTH FOR VERTICAL BARS
        WFT0 = 2.0*RT0*SIN(ANG)   ! INITIAL WIDTH FOR TRANSVERSE BARS
        FRVM0 = 0.0               ! INITIAL FRAZIL VOLUME
        NCLOG = 1
!        WRITE(*,*) NCLOG,'CLOGGING IS ON',WFV0,WFT0
      ENDIF
!
      IF(NCLOG.EQ.0.OR.NCLOG.EQ.2) RETURN
!
      SUMCV = 0.0
      SUMCV0 = 0.0
      SUMQX = 0.0
      SUMQY = 0.0
!
      DO I=1,NS
!        WRITE(*,*) I,LIFCG%I(I)
        IF(LIFCG%I(I).EQ.1) THEN
          SUMCV = SUMCV + FCV%R(I)
          SUMQX = SUMQX + U%R(I)*H%R(I)
          SUMQY = SUMQY + V%R(I)*H%R(I)
        ENDIF
!
        IF(LIFCG%I(I).EQ.2) THEN
          SUMCV0 = SUMCV0 + FCV%R(I)
        ENDIF
      ENDDO
!
      AVGCV = SUMCV/FLOAT(NBC)
      AVGCV0 = SUMCV0/FLOAT(NBC)
      AVGQX = SUMQX/FLOAT(NBC)
      AVGQY = SUMQY/FLOAT(NBC)
!
      QCV = SQRT(AVGQX**2.+AVGQY**2.)*AVGCV  ! FRAZIL UNIT DISCHARGE
!
!     vertical bar
      WFV1 = WFV0 + RAT*QCV/HBAR*DELTATH
      WFV0 = WFV1
      DW = DW0 - WFV1
!
!     transverse bar
      IF(NT.EQ.0) THEN
        WFT1 = 0.0
        WFT0 = WFT1
      ELSE
        WFT1 = WFT0 + RAT*QCV/LBAR*DELTATH
        WFT0 = WFT1
      ENDIF
!
      RV1 = WFV1/2.0/SIN(ANG)  ! RADIUS OF VERTICAL BAR;
      RT1 = WFT1/2.0/SIN(ANG)
!
      DV = AMAX1(WFV1,D1) ! max width of the vertical bars excluded from the transverse bar
      AW = HBAR*DW*NV - WFT1*(LBAR-NV*DV)*NT   ! AVAILABLE AREA FOR 1 GRID
      TAW = AW
!
!     FRAZIL VOLUME FOR EACH GRID
      FRVM1 = FRVM0+QCV*(1-EF0)*DELTATH*(WFV1*NV+WFT1*NT)   ! DELTATH = DT
      FRVM0 = FRVM1
!
!     FRAZIL MASS
      CALL FRAZIL_MASS_ON_BAR(RV0,RV1,D1,HBAR,NV,ANG,MFVB,MFVT)
!
!     TRANSVERSE BARS
      IF(NT.EQ.0) THEN
        MFTB = 0.0
        MFTT = 0.0
      ELSE
        CALL FRAZIL_MASS_ON_BAR(RT0,RT1,D2,LBAR,NT,ANG,MFTB,MFTT)
      ENDIF
!
      MFBAR = MFVB + MFTB
      MFGRID = MFVT + MFTT
!
      MASS0 = FRVM0*RHOICE*(1-EF0)
!
      IF(TAW.GT.0) THEN
        WRITE(ICLG,'(12G15.7)') ATL/3600.0,TAW,RV1,RT1,WFV1,WFT1,AVGCV,
     &                       AVGCV0,FRVM0,MFBAR,MFGRID,MASS0
      ELSE
        WRITE(ICLG,'(12G15.7)') ATL/3600.0,TAW,RV1,RT1,WFV1,WFT1,AVGCV,
     &                       AVGCV0,FRVM0,MFBAR,MFGRID,MASS0
        CLOSE(ICLG)
        NCLOG = 2
      ENDIF
!
      RETURN
!
      END SUBROUTINE CLOG_ICE2D
