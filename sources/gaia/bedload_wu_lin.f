!                    ***********************************
                     SUBROUTINE BEDLOAD_WU_LIN
!                    ***********************************
!
     &(NPOIN,DM,DENS,GRAV,
     &XMVS,XMVE,XWC,U2D,V2D,QSC,QSS,HOULE)
!
!***********************************************************************
! GAIA   V9P2                                   21/07/20181
!***********************************************************************
!
!brief    WU AND LIN (2014) TRANSPORT FORMULATION.
!         COASTAL VERSION OF WU WANG AND JIA (2000) GRADED TRANSPORT
!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| DENS           |-->| RELATIVE DENSITY
!| DM             |-->| SEDIMENT GRAIN DIAMETER
!| GRAV           |-->| ACCELERATION OF GRAVITY
!| NPOIN          |-->| NUMBER OF POINTS
!| QSC            |<->| BEDLOAD TRANSPORT RATE
!| QSS            |<->| SUSPENDED TRANSPORT RATE
!| HOULE          |-->| EFFECT OF WAVES
!| XMVS           |-->| SEDIMENT DENSITY
!| XMVE           |-->| WATER DENSITY
!| U2D            |-->| U VELOCITY
!| V2D            |-->| V VELOCITY
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_GAIA, ONLY : DCLA,NUM_ICLA_ISAND,SEDCO,NSICLA,
     &  RATIO_SAND,MU,TOB,TOBW,THETAC,THETAW,NSAND,PI,CF,FW
      IMPLICIT NONE
      ! 2/ GLOBAL VARIABLES
      ! -------------------
      TYPE(BIEF_OBJ),   INTENT(IN)  :: U2D,V2D
      INTEGER,          INTENT(IN)  :: NPOIN
      DOUBLE PRECISION, INTENT(IN)  :: DENS,GRAV,DM,XMVS,XMVE,XWC
      LOGICAL,          INTENT(IN)    :: HOULE
      TYPE(BIEF_OBJ),   INTENT(INOUT) :: QSC,QSS
      ! 3/ LOCAL VARIABLES
      ! ------------------
 
      INTEGER          :: I,ISAND,ICLA
      DOUBLE PRECISION :: PH,PE,C1,T,UMAG,TAUCR,DTHETA,
     &                    QON,QOFF,FCW,UC,UW,X,TAU,COSU,UCW
      DOUBLE PRECISION, PARAMETER :: THETA_CR = 0.03D0
      DOUBLE PRECISION, PARAMETER :: THREEFOURTH = (3.D0/4.D0)
      DOUBLE PRECISION, PARAMETER :: M = -0.6D0
!======================================================================!
!======================================================================!
!                               PROGRAM                                !
!======================================================================!
!======================================================================!
      

      !  INITIAL PARAMERS
      C1 = SQRT(DENS*GRAV*DM**3)
   
      DO I = 1, NPOIN
        IF (NSAND.GT.1) THEN
          !GRANULOMETRY. HIDING AND EXPOSURE FACTORS
          PH = 0.0D0
          PE = 0.0D0
          DO ICLA = 1, NSICLA
            IF(.NOT.SEDCO(ICLA)) THEN
              ISAND=NUM_ICLA_ISAND(ICLA)        
              PH = PH+RATIO_SAND(ISAND,1,I)*DCLA(ICLA)/(DCLA(ICLA)+DM)
              PE = PE+RATIO_SAND(ISAND,1,I)*DM/(DCLA(ICLA)+DM)
            ENDIF  
          ENDDO   
          !critical shear
          TAUCR = THETA_CR*GRAV*DM*(XMVS-XMVE)*(PE/MAX(PH,1.D-6))**M
        ELSE        
          TAUCR = THETA_CR*GRAV*DM*(XMVS-XMVE)
        ENDIF
      
        !TRANSPORT STAGE PARAMETERS!
        UMAG = SQRT(U2D%R(I)**2+V2D%R(I)**2)
        
        IF (HOULE) THEN
          ! paper gives (n'/n)**(3/2) and mu ~ n**2
          
          UC = SQRT(2.D0*TOB%R(I) /(XMVE*CF%R(I)))
          UW = SQRT(2.D0*TOBW%R(I)/(XMVE*FW%R(I)))
          X  = UC**2/MAX(UC**2+UW**2,1.D-6)
          FCW = X*CF%R(I)+(1.D0-X)*FW%R(I)
          DTHETA = PI/180.D0*(THETAW%R(I)-THETAC%R(I))
          
          !"onshore velocity"
          TAU = 0.5D0*XMVE*FCW*(UC**2+UW**2+UC*UW*COS(DTHETA))
          UCW = SQRT(2.D0*TAU/(XMVE*FCW))
          !ucw can only be 0 if uc is zero?
          IF (UC.GT.0.D0 .AND. UCW.GT.0.D0) THEN
            COSU = (UC**2+UCW**2-UW**2)/(2.D0*UCW*UW)
          ELSE
            COSU = 0.D0
          ENDIF
          T = MAX(MU%R(I)**THREEFOURTH*TAU/TAUCR-1.D0,0.D0)
          QON  = C1*5.3D-3*T**2.2D0*COSU
          
          !"offhore velocity"          
          TAU = 0.5D0*XMVE*FCW*(UC**2+UW**2+UC*UW*COS(PI-DTHETA))
          UCW = SQRT(2.D0*TAU/(XMVE*FCW))
          IF (UC.GT.0.D0 .AND. UCW.GT.0.D0) THEN
            COSU = (UC**2+UCW**2-UW**2)/(2.D0*UCW*UW)
          ELSE
            COSU = 0.D0
          ENDIF
          T = MAX(MU%R(I)**THREEFOURTH*TAU/TAUCR-1.D0,0.D0)
          QOFF  = C1*5.3D-3*T**2.2D0*COSU
        
          ! BEDLOAD TRANSPORT RATE   !
          ! offshore and onshore transport
          ! they use the same bed shear for now (no wave non-linearities)
          ! because we neglect cross shore transport, 
          ! the transport rate is projected in the flow direction
        
          QSC%R(I) = 0.5D0*(QON+QOFF)

          !shear stress for suspended transport
          TAU =  SQRT(TOB%R(I)**2+TOBW%R(I)**2 + 
     &            2.D0*TOB%R(I)*TOBW%R(I)*COS(DTHETA))
          T   = MAX(MU%R(I)**THREEFOURTH*TAU/TAUCR-1.D0,0.D0)
        ELSE
          ! paper gives (n'/n)**(3/2) and mu ~ n**2
          T = MAX(MU%R(I)**THREEFOURTH*TOB%R(I)/TAUCR-1.D0,0.D0)
          QSC%R(I) = C1*5.3D-3*T**2.2D0
        ENDIF

        ! SUSPENDED TRANSPORT RATE !
        QSS%R(I) = C1*2.62D-5*(T*UMAG/XWC)**1.74D0
      ENDDO
!======================================================================!
!     SOLID DISCHARGE IS TRANSFORMED IN [kg/(m*s)]
!
      CALL OS('X=CX    ', X=QSC, C=XMVS)
      CALL OS('X=CX    ', X=QSS, C=XMVS)

!======================================================================!
      RETURN
      END SUBROUTINE BEDLOAD_WU_LIN