!                      **********************
                       MODULE FREEZEUP_KHIONE
!                      **********************
!
!***********************************************************************
! KHIONE   V7P3
!***********************************************************************
!
!brief    Module containing all subroutines to deal with the physics
!+        of freeze-up and frazil ice growth, at a node level.
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
      PRIVATE
      PUBLIC :: THERMAL_GROWTH,MELTING_POINT,
     &          NUSSELT,BUOYANCY_VELOCITY,
     &          EROSION_DEPOSITION,CLOGGED_ON_BAR
!
!=======================================================================
!
      CONTAINS
!
!=======================================================================
!
!                    *************************
                     SUBROUTINE THERMAL_GROWTH
!                    *************************
!
     &  ( I,TN,TFRZ,DT,SRCFK_EXP,SRCFK_IMP,SUM_SRCF,SUM_FRZL)
!
!***********************************************************************
! KHIONE   V7P2
!***********************************************************************
!
!brief    Source term for frazil cristals thermal growth/decay
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| I         |-->| CELL INDEX
!| TN        |-->| TRACERS
!| TFRZ      |-->| FREEZING TEMPERATURE
!| DT        |-->| TIME STEP
!| SRCFK_EXP |<->| EXPLICIT SOURCE OF FRAZIL FOR EACH CLASS
!| SUM_SRCF  |<->| SUM OF THERMAL GROWTH SOURCES (FOR TEMPERATURE SRC)
!| SUM_FRZL  |<->| SUM OF FRAZIL (TOTAL FRAIL CONC. FOR TEMPERATURE SRC)
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_KHIONE, ONLY : NC_FRA,IND_FRA,IND_T,
     &  RHO_ICE,LH_ICE,TC_WT,RK_FRZL,EK_FRZL,VK_FRZL,
     &  NUSST,NUSSI,NUSS,EXPLICIT_TGM
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ), INTENT(IN)       :: TN
      INTEGER, INTENT(IN)              :: I
      DOUBLE PRECISION, INTENT(IN)     :: DT,TFRZ
      DOUBLE PRECISION, INTENT(INOUT)  :: SUM_SRCF,SUM_FRZL
      DOUBLE PRECISION, INTENT(INOUT)  :: SRCFK_EXP(NC_FRA)
      DOUBLE PRECISION, INTENT(INOUT)  :: SRCFK_IMP(NC_FRA)
      DOUBLE PRECISION, PARAMETER      :: CV0 = 1.E-16
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER                          :: K,J
      DOUBLE PRECISION                 :: TWAT,FRZL,FRZL_KP1,FRZL_KM1
      DOUBLE PRECISION                 :: CK,QK
      DOUBLE PRECISION                 :: SRCF(NC_FRA)
      DOUBLE PRECISION                 :: RM1,RP1,FACT
!
!-----------------------------------------------------------------------
!
!     ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!     COMPUTING THERMAL GROWTH/DECAY 
!     ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
! ~~> LOOP ON ALL CLASS OF FRAZIL CRISTALS
      DO K=1,NC_FRA
        J = IND_FRA+K-1
        TWAT = TN%ADR(IND_T)%P%R(I)
        FRZL = TN%ADR(J)%P%R(I)
!
! ~~>   COMPUTE NUSSLET NUMBER OF FRAZIL CLASS K
        IF (NUSSI.EQ.1) THEN
          NUSST(K) = NUSS
        ELSE IF (NUSSI.EQ.2) THEN
          NUSST(K) = NUSSELT(RK_FRZL(K), 0.2D0, 4.D-4, 2.D-6)
        ENDIF
!
! ~~>   COMPUTING THERMAL GROWTH / DECAY
        IF( TWAT.GE.TFRZ .AND. FRZL.LE.CV0 ) THEN
          SRCF(K) = 0.D0
        ELSE
          QK = NUSST(K)*TC_WT/EK_FRZL(K)
          SRCF(K) = 2.D0*QK/(RK_FRZL(K)*RHO_ICE*LH_ICE)
        ENDIF
      ENDDO
!
!     ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!     COMPUTING MASS EXCHANGES BETWEEN CALSSES
!     ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      SUM_SRCF = 0.D0
      SUM_FRZL = 0.D0
!
! ~~> LOOP ON ALL CLASS OF FRAZIL CRISTALS
      DO K=1,NC_FRA
        J = IND_FRA+K-1
        TWAT = TN%ADR(IND_T)%P%R(I)
        FRZL = TN%ADR(J)%P%R(I)
        FRZL_KP1 = TN%ADR(MIN(J+1,IND_FRA+NC_FRA-1))%P%R(I)
        FRZL_KM1 = TN%ADR(MAX(J-1,IND_FRA))%P%R(I)
!
! ~~>   COMPUTING MINIMUM FRAZIL CONC.
        CK = MAX(CV0, FRZL)
        CK = MAX(CK, VK_FRZL(K))
!
!       ~~~~~~~~~~~~~~~~~~~~~~~
!       EXPLICIT IMPLEMENTATION
!       ~~~~~~~~~~~~~~~~~~~~~~~
        IF(EXPLICIT_TGM.EQV..TRUE.) THEN
          SRCF(K) = SRCF(K)*(TFRZ-TWAT)*CK
!
! ~~>     COMPUTING SOURCE TERM OF FRAZIL CONC. (MONO-CLASS)
          IF(NC_FRA.EQ.1) THEN
!           MAXIMAL DECAY = -FRZL/DT
            SRCFK_EXP(K) = MAX(-FRZL/DT, SRCF(K))
!
! ~~>     COMPUTING SOURCE TERM OF FRAZIL CONC. OF CLASS K
          ELSE
            RM1 = (RK_FRZL(MAX(K-1, 1))/RK_FRZL(K))**3
            RP1 = (RK_FRZL(MIN(K+1,NC_FRA))/RK_FRZL(K))**3
!
!           TODO: TEST
!           MAXIMAL MASS EXCHANGES
!            IF(K.NE.NC_FRA) THEN
!              IF(TWAT.LT.TFRZ) THEN
!                FACT = 1.D0/(RP1-1.D0)
!                IF(FACT*SRCF(K).GE.FRZL/DT) THEN
!                  SRCF(K) = FRZL/(DT*FACT)
!                ENDIF
!              ELSEIF(TWAT.GT.TFRZ) THEN
!                FACT = 1.D0/(1.D0-(1.D0/RP1))
!                IF(FACT*SRCF(K).GE.FRZL_KP1/DT) THEN
!                  SRCF(K) = FRZL_KP1/(DT*FACT)
!                ENDIF
!              ENDIF
!            ENDIF
!
!           SOURCE TERM FOR CLASS K
            IF(K.EQ.1) THEN
!             SMALLEST CRISTAL: DOESN'T EXCHANGE WITH LOWER CLASS
              SRCFK_EXP(K) = -SRCF(K)/(RP1-1.D0)
            ELSEIF(K.EQ.NC_FRA) THEN
!             BIGGEST CRISTAL: DOESN'T EXCHANGE WITH HIGHER CLASS
              SRCFK_EXP(K) = SRCF(K-1)/(1.D0-RM1)
            ELSE
!             MEDIUM CRISTAL
              SRCFK_EXP(K) = SRCF(K-1)/(1.D0-RM1) - SRCF(K)/(RP1-1.D0)
            ENDIF
          ENDIF
!
!       ~~~~~~~~~~~~~~~~~~~~~~~
!       IMPLICIT IMPLEMENTATION
!       ~~~~~~~~~~~~~~~~~~~~~~~
        ELSE
!
! ~~>     COMPUTING SOURCE TERM OF FRAZIL CONC. (MONO-CLASS)
          IF(NC_FRA.EQ.1) THEN
            SRCFK_EXP(K) = 0.D0
            SRCFK_IMP(K) = SRCF(K)*(TFRZ-TWAT)
            SRCF(K) = SRCF(K)*CK
!
! ~~>     COMPUTING SOURCE TERM OF FRAZIL CONC. OF CLASS K
          ELSE
            RM1 = (RK_FRZL(MAX(K-1, 1))/RK_FRZL(K))**3
            RP1 = (RK_FRZL(MIN(K+1,NC_FRA))/RK_FRZL(K))**3
!
!           SOURCE TERM FOR CLASS K
            IF(K.EQ.1) THEN
              SRCFK_EXP(K) = 0.D0
              SRCFK_IMP(K) = -SRCF(K)*(TFRZ-TWAT)/(RP1-1.D0)
            ELSEIF(K.EQ.NC_FRA) THEN
              SRCFK_EXP(K) = SRCF(K-1)*(TFRZ-TWAT)/(1.D0-RM1)
              SRCFK_IMP(K) = 0.D0
            ELSE
              SRCFK_EXP(K) = SRCF(K-1)*(TFRZ-TWAT)/(1.D0-RM1)
              SRCFK_IMP(K) = -SRCF(K)*(TFRZ-TWAT)/(RP1-1.D0)
            ENDIF
!
            SRCF(K) = SRCF(K)*CK
!
          ENDIF
!
        ENDIF
!
!       SUMMING SRCF AND FRAZIL CONC.
        SUM_SRCF = SUM_SRCF + SRCF(K)
        SUM_FRZL = SUM_FRZL + TN%ADR(J)%P%R(I)
!
!     END LOOP ON CLASSES
      ENDDO
!
      RETURN
!
!-----------------------------------------------------------------------
!
      END SUBROUTINE THERMAL_GROWTH
!
!=======================================================================
!
!              *********************************
               DOUBLE PRECISION FUNCTION NUSSELT
!              *********************************
!
     &  ( RADIUS, ALPHA, EPS, NUT )
!
!***********************************************************************
! KHIONE   V8P2
!***********************************************************************
!
!brief    Computes the NUsselt number for thermal growth
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| RADIUS   |-->| RADIUS OF FRAZIL PARTICLE
!| ALPHA    |-->| TURBULENT INTENSITY
!| EPS      |-->| TURBULENT DISSIPATION RATE
!| NUT      |-->| TURBULENT VISCOSITY
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_KHIONE, ONLY : TC_WT, CP_EAU, RO0, XNU
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN)     :: RADIUS, ALPHA, EPS, NUT
      DOUBLE PRECISION                 :: MSTAR, KOLML, PR, PR12, PR13
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      KOLML = (XNU**3D0/EPS)**(1.D0/4.D0)
      MSTAR = RADIUS/KOLML
      PR = RO0*CP_EAU*NUT/TC_WT
      PR12 = PR**0.5D0
      PR13 = PR**(1.D0/3.D0)
!
      IF (MSTAR .LE. 1.D0/PR12) THEN
        NUSSELT = 1.D0 + 0.17D0*MSTAR*PR12
      ELSE IF ((1.D0/PR12 .LT. MSTAR) .AND. (MSTAR .LE. 1.D0)) THEN
        NUSSELT = 1.D0 + 0.55D0*(MSTAR**(2.D0/3.D0))*PR13
      ELSE IF (MSTAR .GT. 1.D0) THEN
        IF (ALPHA*MSTAR**(4.D0/3.D0) .LE. 1.E3) THEN
          NUSSELT = 1.1D0 + 0.77D0*(ALPHA**0.035D0)
     &              *(MSTAR**(2.D0/3.D0))*PR13
        ELSE
          NUSSELT = 1.1D0 + 0.77D0*(ALPHA**0.25D0)*MSTAR*PR13
        ENDIF
      ELSE
        NUSSELT = 1.D0
      ENDIF
!
      RETURN
!
!-----------------------------------------------------------------------
!
      END FUNCTION NUSSELT
!
!=======================================================================
!
!           *******************************************
            DOUBLE PRECISION FUNCTION BUOYANCY_VELOCITY
!           *******************************************
!
     &  ( RADIUS, THICKNESS )
!
!***********************************************************************
! KHIONE   V8P2
!***********************************************************************
!
!brief    Computes the buoyancy velocity of frazil particles
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| RADIUS    |-->| RADIUS OF FRAZIL PARTICLE
!| THICKNESS |-->| THICKNESS OF FRAZIL PARTICLE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_KHIONE, ONLY : IBUOY, NC_FRA, XNU, DE,
     &                                RO0, RHO_ICE
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN)     :: RADIUS, THICKNESS
      DOUBLE PRECISION, PARAMETER      :: CKD = 0.47D0
      DOUBLE PRECISION, PARAMETER      :: GRAV = 9.81D0
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IF (IBUOY.EQ.0) THEN
!       DALY (1984)
        BUOYANCY_VELOCITY = 30.D0*RADIUS**1.2D0

      ELSE IF (IBUOY.EQ.1) THEN
!       MATOUSEK (1992)
        BUOYANCY_VELOCITY = 1.31D-5*((2.D0*RADIUS)**0.29D0)
     &                             *(THICKNESS**0.61D0)/XNU

      ELSE IF (IBUOY.EQ.2) THEN
!       GOSIK & OSTERKAMP (1983)
        BUOYANCY_VELOCITY = SQRT(4.D0*(RO0-RHO_ICE)
     &                      *GRAV*RADIUS/(DE*RO0*CKD))
!
      ENDIF
!
      RETURN
!
!-----------------------------------------------------------------------
!
      END FUNCTION BUOYANCY_VELOCITY
!
!=======================================================================
!
!              ***************************************
               DOUBLE PRECISION FUNCTION MELTING_POINT
!              ***************************************
!
     &  ( SAL )
!
!***********************************************************************
! KHIONE   V7P2
!***********************************************************************
!
!brief    Computes the melting point as a function of salinity
!
!reference:
!+   Millero, F.J. “Freezing point of seawater”. In “Eighth Report of
!+     the Joint Panel on Oceanographic Tables and Standards”,
!+     UNESCO Tech. Pap. Mar. Sci. No.28, Annex 6. UNESCO, Paris, 1978
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| SAL   |-->| SALINITY CONCENTRATION
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN)     :: SAL
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
      MELTING_POINT =
     &  -0.0575*SAL + 0.001710523*( SAL**1.5D0 )
     &  -0.0002154996*( SAL**2 )
!    &  -0.00753 * PRESSURE BELOW SURFACE
!
      RETURN
!
!-----------------------------------------------------------------------
!
      END FUNCTION MELTING_POINT
!
!=======================================================================
!
!                   *****************************
                    SUBROUTINE EROSION_DEPOSITION
!                   *****************************
!
     &  ( FRZL,SRCF,THETA0,THETA1,BETA1,VBB,THIFEMF,HUN,
     &    ANFEM,VMAG,DEPTH,ISBAR )
!
!***********************************************************************
! KHIONE   V7P2
!***********************************************************************
!
!brief    Computes frazil ice sink/source term due to deposition/erosion
!         under the ice cover
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| ANFEM   |-->| CONCENTRATION OF SURFACE ICE PARTICLES
!| BETA1   |-->| RATE OF REENTRAINMENT OF SURFACE ICE PER UNIT AREA
!| DEPTH   |-->| WATER DEPTH
!| FRZL    |-->| FRAZIL CONCENTRATION
!| HUN     |-->| UNCOVERED ICE THICKNESS
!| ISBAR   |-->| WHETHER OR NOT ICE SETTLES AT THE SURFACE OR ON A BAR
!| SRCF    |<->| EXPLICIT SOURCE OF FRAZIL
!| THETA0  |-->| PROBABILITY OF DEPOSITION OF FRAZIL - OPEN WATER
!| THETA1  |-->| PROBABILITY OF DEPOSITION OF FRAZIL - ICE
!| THIFEMF |-->| FRAZIL ICE THICKNESS
!| VBB     |-->| BUOYANCY VELOCITY OF FRAZIL GRANULES
!| VMAG    |-->| CURRENT VELOCITY MAGNITUDE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_KHIONE, ONLY : AF, SURF_EF
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN)     :: FRZL,ANFEM
      DOUBLE PRECISION, INTENT(INOUT)  :: SRCF
      DOUBLE PRECISION, INTENT(IN)     :: THETA0,THETA1,BETA1
      DOUBLE PRECISION, INTENT(IN)     :: VMAG,DEPTH,VBB,THIFEMF,HUN
      LOGICAL, INTENT(IN)              :: ISBAR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION HE,PV
!
!-----------------------------------------------------------------------
!
!     NODES ON THE BAR: NO DEPOSITION ON THE WATER SURFACE
      IF( ISBAR ) THEN
        PV = ( AF*VMAG )/DEPTH * FRZL
!     NO BAR: DEPOSITION ON WATER SURFACE
      ELSE
        PV = ( (THETA0*VBB*(1-ANFEM) ) +
     &    ( THETA1*VBB*ANFEM) )/DEPTH * FRZL
      ENDIF
!
!     EROSION / DEPOSITION SOURCE TERM
      HE = ( 1.D0-SURF_EF ) * ( THIFEMF + HUN )
      SRCF = (BETA1*HE*ANFEM)/DEPTH - PV
!
      RETURN
!
!-----------------------------------------------------------------------
!
      END SUBROUTINE EROSION_DEPOSITION
!
!=======================================================================
!
!                    *************************
                     SUBROUTINE CLOGGED_ON_BAR
!                    *************************
!
     &  ( RFR0,RFR1,DB,BAR,NBAR,ANG1,FM1,FMT )
!
!***********************************************************************
! KHIONE   V7P3
!***********************************************************************
!
!brief    Computes the accumulated mass on vertical and/or
!         transverse bars.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| ANG1   |-->| ACCUMULATION ANGLE
!| BAR    |-->| PHYSICAL SIZE OF LENGTHS OF THE BAR
!| DB     |-->| BAR DIAMETER
!| FM1    |<->| MASS OF FRAZIL ICE ACCULATED ON ONE BAR
!| FMT    |<->| TOTAL MASS ACCUMULATED
!| NBAR   |-->| REPRESENTATIVE NUMBER OF BAR
!| RFR0   |-->| INITIAL RADIUS BEFORE THE FRAZIL ICE ACCUMULATION
!| RFR1   |-->| RADIUS OF THE FRAZIL ICE ACCUMULATION
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_KHIONE, ONLY : RHO_ICE,CLOG_EF
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN)    :: NBAR
      DOUBLE PRECISION, INTENT(IN)    :: RFR0,RFR1,BAR,ANG1,DB
      DOUBLE PRECISION, INTENT(INOUT) :: FM1,FMT
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION :: RB,DR,AMNU,ASH,RATIO,ADONT,AICE
!
!-----------------------------------------------------------------------
!
!      RB = RFR0/2.0/COS(ANG1)
      RB = DB/2.D0
      DR = 2*RB - RFR0
!
      AMNU = RFR0**2*COS(ANG1)*SIN(ANG1) + 2*ANG1*RB**2 -
     &       RB**2*COS(2*ANG1)*SIN(2*ANG1)
      ASH = 2*ANG1*RB**2 - (ANG1*RFR0**2 - RB*RFR0*SIN(ANG1)) ! SHADE AREA
!
      IF (RFR1.GT.2*RB) THEN
        AICE = ANG1*RFR1**2 - AMNU
      ELSE
        ADONT = ( RFR1**2 - RFR0**2 )*ANG1
        RATIO = ( RFR1 - RFR0 ) / DR
        AICE = ADONT - RATIO*ASH
      ENDIF
!
      FM1 = AICE*BAR*RHO_ICE*( 1.D0-CLOG_EF )
      FMT = FM1*NBAR
!
      RETURN
!
!-----------------------------------------------------------------------
!
      END SUBROUTINE CLOGGED_ON_BAR
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      END MODULE FREEZEUP_KHIONE
