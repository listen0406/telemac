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
     &  ( TWAT,FRZL,FRZL_KP1,TFRZ,DT,K,NK,SRCF,SRCF_CK )
!
!***********************************************************************
! KHIONE   V7P2
!***********************************************************************
!
!brief    Source term for frazil cristals thermal growth/decay
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| TWAT    |-->| WATER TEMPERATURE
!| FRZL    |-->| FRAZIL CONCENTRATION OF CLASS K
!| FRZL_KP1|-->| FRAZIL CONCENTRATION OF CLASS K+1
!| TFRZ    |-->| FREEZING TEMPERATURE
!| DT      |-->| TIME STEP
!| K       |-->| CLASS OF INTEREST
!| NK      |-->| NUMBER OF CLASS
!| SRCF    |<->| FRAZIL CONC. PASSING FROM CLASS K TO CLASS K+1
!| SRCF_CK |<->| EXPLICIT SOURCE OF FRAZIL FOR CLASS
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_KHIONE, ONLY : DE,RHO_ICE,LH_ICE,TC_WT,CV0,
     &  RK_FRZL,AK_FRZL,VK_FRZL,NUSST
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)              :: K,NK
      DOUBLE PRECISION, INTENT(IN)     :: TWAT,FRZL,FRZL_KP1,TFRZ,DT
      DOUBLE PRECISION, INTENT(INOUT)  :: SRCF,SRCF_CK
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION CK,QK,SRCF0,FAC1,FAC0,RKSQ
      DOUBLE PRECISION, PARAMETER :: AUX = 1.E8
!
!-----------------------------------------------------------------------
!
! ~~> SAVING SOURCE TERM OF THE CLASS K-1
      SRCF0 = SRCF
!
! ~~> COMPUTING NUMBER OF PARTICLES PER UNIT VOLUME
      CK = MAX(CV0, FRZL)
      CK = MAX(CK, VK_FRZL(K))
!
!     ****************debug**************
!      WRITE(*,*) "CLASSE K"
!      WRITE(*,*) K
!      WRITE(*,*) "VK"
!      WRITE(*,*) VK_FRZL(K)
!      WRITE(*,*) "CK"
!      WRITE(*,*) CK
!     ****************debug**************
!
! ~~> COMPUTING THERMAL GROWTH / DECAY
      IF( TWAT.GE.TFRZ .AND. FRZL.LE.CV0 ) THEN
        SRCF = 0.D0
      ELSE
        QK = NUSST(K)*TC_WT*(TFRZ-TWAT)/DE
        SRCF = 2.D0*QK*CK/(RK_FRZL(K)*RHO_ICE*LH_ICE)
!
!       ****************debug**************
!        WRITE(*,*) "QK"
!        WRITE(*,*) QK
!        WRITE(*,*) "TFRZ-TWAT"
!        WRITE(*,*) TFRZ-TWAT
!        WRITE(*,*) "SRCF"
!        WRITE(*,*) SRCF
!        CALL PLANTE(1)
!       ****************debug**************
      ENDIF
!
! ~~> COMPUTING SOURCE TERM OF FRAZIL CONC. (MONO-CLASS)
      IF(NK.EQ.1) THEN
!       MAXIMAL DECAY = -FRZL/DT
        SRCF_CK = MAX(-FRZL/DT, SRCF)
!
! ~~> COMPUTING SOURCE TERM OF FRAZIL CONC. OF CLASS K
      ELSE
!       DIFFERENTIAL VOLUMES BETWEEN CLASSES
!        FAC0 = VK_FRZL(K) - VK_FRZL(MAX(K-1, 1))
!        FAC1 = VK_FRZL(MIN(K+1,NK)) - VK_FRZL(K)
        RKSQ = AUX*RK_FRZL(K)**2
        FAC0 = RKSQ - AUX*RK_FRZL(MAX(K-1,1))**2
        FAC1 = AUX*RK_FRZL(MIN(K+1,NK))**2
        FAC1 = FAC1 - RKSQ
!
!       ****************debug**************
!        WRITE(*,*) "FAC0"
!        WRITE(*,*) FAC0
!        WRITE(*,*) "FAC1"
!        WRITE(*,*) FAC1
!       ****************debug**************
!
!       MAXIMAL MASS EXCHANGES BETWEEN CLASSES
        IF(TWAT.LT.TFRZ) THEN
          IF(VK_FRZL(K)*SRCF/FAC1.GE.FRZL/DT) THEN
            SRCF = FAC1*FRZL/(DT*VK_FRZL(K))
          ENDIF
        ELSEIF(TWAT.GT.TFRZ.AND.K.NE.NK) THEN
          IF(VK_FRZL(K+1)*SRCF/FAC1.GE.FRZL_KP1/DT) THEN
            SRCF = FAC1*FRZL_KP1/(DT*VK_FRZL(K+1))
          ENDIF
        ENDIF
!
!       SOURCE TERM FOR CLASS K
!       -> RECIEVE FROM LOWER CLASS K-1
!       -> SEND TO HIGHER CLASS K+1
        FAC0 = RKSQ/FAC0
        FAC1 = RKSQ/FAC1
        IF(K.EQ.1) THEN
!         SMALLEST CRISTAL: DOESN'T RECEIVE FROM LOWER CLASS
!          SRCF_CK = -VK_FRZL(K)*SRCF/FAC1
          SRCF_CK = -FAC1*SRCF
        ELSEIF(K.EQ.NK) THEN
!         BIGGEST CRISTAL: DOESN'T SEND TO HIGHER CLASS
!          SRCF_CK = VK_FRZL(K)*SRCF0/FAC0
          SRCF_CK = FAC0*SRCF0
        ELSE
!         MEDIUM CRISTAL
!          SRCF_CK = VK_FRZL(K)*(SRCF0/FAC0-SRCF/FAC1)
          SRCF_CK = FAC0*SRCF0 - FAC1*SRCF
        ENDIF
!
!       ****************debug**************
!        WRITE(*,*) "SRCF_CK"
!        WRITE(*,*) SRCF_CK
!       ****************debug**************
      ENDIF
!
      RETURN
!
!-----------------------------------------------------------------------
!
      END SUBROUTINE THERMAL_GROWTH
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
!| FRZL    |-->| FRAZIL CONCENTRATION
!| SRCF    |<->| EXPLICIT SOURCE OF FRAZIL
!| THETA0  |-->|
!| THETA1  |-->|
!| BETA1   |-->|
!| VBB     |-->| BUOYANCY VELOCITY OF FRAZIL GRANULES
!| THIFEMF |-->|
!| HUN     |-->|
!| ANFEM   |-->| CONCENTRATION OF SURFACE ICE PARTICLES
!| VMAG    |-->| CURRENT VELOCITY MAGNITUDE
!| DEPTH   |-->| WATER DEPTH
!| ISBAR   |-->| WHETHER OR NOT ICE SETTLES AT THE SURFACE OR ON A BAR
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_KHIONE, ONLY : AF,SURF_EF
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
!| TWAT    |-->| WATER TEMPERATURE
!| FRZL    |-->| FRAZIL CONCENTRATION
!| SRCT    |<->| EXPLCIIT SOURCE OF TEMPERATURE
!| SRCF    |<->| EXPLICIT SOURCE OF FRAZIL
!| ANFEM   |-->| CONCENTRATION OF SURFACE ICE PARTICLES
!| DT      |-->| TIME STEP
!| VMAG    |-->| CURRENT VELOCITY MAGNITUDE
!| DEPTH   |-->| WATER DEPTH
!| ISBAR   |-->| WHETHER OR NOT ICE SETTLES AT THE SURFACE OR ON A BAR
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
!=======================================================================
!
      END MODULE FREEZEUP_KHIONE
