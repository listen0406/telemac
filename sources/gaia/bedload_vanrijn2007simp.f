!                    ***********************************
                     SUBROUTINE BEDLOAD_VANRIJN2007SIMP
!                    ***********************************
!
     &(NPOIN,DM,DENS,GRAV,DSTAR,
     &XMVS,HN,TW,UW,U2D,V2D,QSC,QSS,HOULE)
!
!***********************************************************************
! GAIA   V9P2                                   21/07/20181
!***********************************************************************
!
!brief    VAN RIJN BEDLOAD 2007 TRANSPORT FORMULATION.
!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| DENS           |-->| RELATIVE DENSITY
!| DM             |-->| SEDIMENT GRAIN DIAMETER
!| DSTAR          |-->| NON-DIMENSIONAL DIAMETER
!| GRAV           |-->| ACCELERATION OF GRAVITY
!| MU             |<->| CORRECTION FACTOR FOR BED ROUGHNESS
!| NPOIN          |-->| NUMBER OF POINTS
!| QSC            |<->| BEDLOAD TRANSPORT RATE
!| TW             |-->| WAVE PERIOD (S)
!| HN             |-->| WATER DEPTH
!| HOULE          |-->| EFFECT OF WAVE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_GAIA, ONLY : D90,TYPE_HOULE
      IMPLICIT NONE
      ! 2/ GLOBAL VARIABLES
      ! -------------------
      TYPE(BIEF_OBJ),   INTENT(IN)  :: U2D,V2D,HN,UW,TW
      INTEGER,          INTENT(IN)  :: NPOIN
      DOUBLE PRECISION, INTENT(IN)  :: DENS,GRAV,DM,DSTAR,XMVS
      LOGICAL,          INTENT(IN)    :: HOULE
      TYPE(BIEF_OBJ),   INTENT(INOUT) :: QSC,QSS
      ! 3/ LOCAL VARIABLES
      ! ------------------
      INTEGER          :: I
      DOUBLE PRECISION :: C1,C3,C4,C5,C6,C7,T,GAMMA
      DOUBLE PRECISION :: UCRC,UCRW,UCR,BETA,UEFF,UMAG
      DOUBLE PRECISION :: USCR,TS,ACSUSP
!======================================================================!
!======================================================================!
!                               PROGRAM                                !
!======================================================================!
!======================================================================!
      
      C1 = SQRT(DENS*GRAV*DM)
      C3 = 0.03D0*DM*DSTAR**(-0.6D0)
      C4 = 0.24D0*(DENS*GRAV)**0.66D0*DM**0.33D0
      C5 = 0.95D0*(DENS*GRAV)**0.57D0*DM**0.43D0
      C6 = 0.19D0*DM**0.10D0
      C7 = 8.50D0*DM**0.60D0

      !THETA CRITICAL FOR SUSPENSION SEDIMENT [EQ. 3.2] 
      ACSUSP = 0.3D0/(1.D0+DSTAR)+0.1D0*
     &       (1.D0-EXP(-0.05D0*DSTAR))

      IF (TYPE_HOULE.EQ.2)THEN
        GAMMA = 0.4D0
      ELSE
        GAMMA = 0.8D0
      ENDIF
      DO I = 1, NPOIN
        ! ****************************** !
        ! I - TRANSPORT STAGE PARAMETER  !
        ! ****************************** !
        UMAG = SQRT(U2D%R(I)**2+V2D%R(I)**2)
        IF (DM.LE.5.D-4) THEN
          UCRC = C6*LOG10(4.D0*HN%R(I)/D90)
        ELSE
          UCRC = C7*LOG10(4.D0*HN%R(I)/D90)
        ENDIF
        IF (HOULE) THEN
          IF (DM.LE.5.D-4) THEN
            UCRW = C4*TW%R(I)**0.33D0
          ELSE
            UCRW = C5*TW%R(I)**0.14D0
          ENDIF
          BETA = UMAG/MAX(UMAG+UW%R(I),1.D-6)
          UCR  = BETA*UCRC +(1.0D0-BETA)*UCRW
          UEFF = UMAG+GAMMA*UW%R(I)
        ELSE
          UCR  = UCRC
          UEFF = UMAG
        ENDIF

        IF(UEFF.LE.UCR) THEN
          T = 0.D0
        ELSE
          T = ABS(UEFF-UCR)/C1
        ENDIF

       !	CRITICAL VELOCITY FOR SUSPENSION [EQ. 3.3]
        USCR = 5.75D0*C1*LOG10(2.D0*HN%R(I)/DM)*SQRT(ACSUSP)
        IF(UEFF.LE.USCR) THEN
          TS = 0.D0
        ELSE
          TS = ABS(UEFF-USCR)/C1
        ENDIF


        ! ***************************** !
        ! II - BEDLOAD TRANSPORT RATE   !
        ! ***************************** !
        QSC%R(I) = 0.015D0*UMAG*HN%R(I)*
     &       ((DM/HN%R(I))**1.2D0)*(T**1.5D0)
        ! ****************************** !
        ! III - SUSPENDED TRANSPORT RATE !
        ! ****************************** !
        QSS%R(I) = C3*UMAG*TS**2.D0

      ENDDO
!======================================================================!
!     SOLID DISCHARGE IS TRANSFORMED IN [kg/(m*s)]
!
      CALL OS('X=CX    ', X=QSC, C=XMVS)
      CALL OS('X=CX    ', X=QSS, C=XMVS)

!======================================================================!
      RETURN
      END SUBROUTINE BEDLOAD_VANRIJN2007SIMP