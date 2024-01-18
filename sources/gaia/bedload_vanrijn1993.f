!                    ******************************
                     SUBROUTINE BEDLOAD_VANRIJN1993
!                    ******************************
!
     &     (NPOIN,DCLA,DENS,GRAV,XMVS,HN,U2D,V2D,QSC,QSS,XWC,
     &            UCRP, COEFCR, SLOPEFF)
!
!***********************************************************************
! SISYPHE   V7P2                                   21/07/2018
!***********************************************************************
!
!brief    VAN RIJN BEDLOAD 1993 TRANSPORT FORMULATION.
!
!history  ALEXANDER BREUGEM & EFSTRATIOS FONIAS (IMDC)
!+        19/06/2018
!+        V7P2
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| DENS           |-->| RELATIVE DENSITY
!| DCLA             |-->| SEDIMENT GRAIN DIAMETER
!| GRAV           |-->| ACCELERATION OF GRAVITY
!| XWC            |-->| SETTLING VELOCITY
!| NPOIN          |-->| NUMBER OF POINTS
!| QSC            |<->| BEDLOAD TRANSPORT RATE
!| QSS            |<->| BEDLOAD TRANSPORT RATE
!| HN             |-->| WATER DEPTH
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE INTERFACE_GAIA_BEDLOAD,
     &     EX_BEDLOAD_VANRIJN1993 => BEDLOAD_VANRIJN1993
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_GAIA , ONLY : HOULE,D90,UW,ZERO, THETAC,THETAW
      IMPLICIT NONE
      ! 2/ GLOBAL VARIABLES
      ! -------------------
      TYPE(BIEF_OBJ),   INTENT(IN)  :: U2D,V2D,HN, COEFCR
      INTEGER,          INTENT(IN)  :: NPOIN,SLOPEFF
      DOUBLE PRECISION, INTENT(IN)  :: DENS, GRAV, DCLA
      DOUBLE PRECISION, INTENT(IN)  :: XMVS,XWC
      TYPE(BIEF_OBJ),   INTENT(INOUT) :: QSC,QSS
      TYPE(BIEF_OBJ),   INTENT(INOUT) :: UCRP ! WORK ARRAY T1

      ! 3/ LOCAL VARIABLES
      ! ------------------
      INTEGER          :: I
      DOUBLE PRECISION :: UCR,UEFF,UMAG,DGD
      DOUBLE PRECISION :: ME,MR,R,UWAV,QB,DEG2RAD, PHI

!======================================================================!
!======================================================================!
!                               PROGRAM                                !
!======================================================================!
!======================================================================!


      DEG2RAD = 4.D0 * ATAN( 1.D0 )/180.0D0

      CALL CPSTVC(QSC,UCRP)
      CALL OS('X=C     ', X=UCRP, C=1.D0)
!
!     SLOPE EFFECT: SOULBY FORMULATION OR APSLEY & STANSBY
!
      IF(SLOPEFF.EQ.2.OR.SLOPEFF.EQ.3) THEN
        ! CHANGING UCRIT WHICH IS PROPORTIONAL TO SQRT(SHIELDSCRIT)
        DO I = 1,NPOIN
          UCRP%R(I) = SQRT(COEFCR%R(I))
        ENDDO
      ENDIF

      DGD = SQRT(DENS*GRAV*DCLA)

      DO I = 1, NPOIN
        ! ****************************** !
        ! I - TRANSPORT STAGE PARAMETER  !
        ! ****************************** !
	UMAG = SQRT(U2D%R(I)**2+V2D%R(I)**2)
        IF (DCLA < 0.0005D0) THEN
          UCR = 0.19D0*(DCLA**0.1D0)*LOG10(4.D0*MAX(HN%R(I),D90)/D90)
        ELSE
          UCR = 8.50D0*(DCLA**0.6D0)*LOG10(4.D0*MAX(HN%R(I),D90)/D90)
        ENDIF
        UCR = UCR*UCRP%R(I)
	IF (HOULE) THEN
	  !note that factor 2.0d0 is to calculate urms to upeak
	  !it should be the offshore velocity in case wave non-linearity is taken into account
          UWAV = SQRT(2.0D0)*UW%R(I)
  	  UEFF = SQRT(UMAG**2+UWAV**2)
	ELSE
          UEFF = UMAG
	ENDIF

        ME = MAX(UEFF-UCR,0.0D0)/DGD
        MR = UEFF/DGD

        ! ***************************** !
        ! II - BEDLOAD TRANSPORT RATE   !
        ! ***************************** !

        QB = 0.006D0*XWC*DCLA*SQRT(MR)*ME**0.7D0

        !separation between wave and current directions
        R = MAX((UWAV-UCR)**3,0.0D0)/MAX((UMAG-UCR)**3,ZERO)
        !in current direction
        IF (R.LT.100.0D0) THEN
          PHI =  DEG2RAD*(THETAW%R(I)-THETAC%R(I))
          QSC%R(I) = QB/(SQRT(1.0D0+R**2+ABS(R)*COS(PHI)))
          !PHI = angle between current and wave direction for which Van Rijn (2003) suggests a constant value of 9.
        ELSE
          QSC%R(I) = 0.0D0
        ENDIF
        !in wave direction
!        IF (R.GT.0.1D0) THEN
!          QSC_WAVE = QB*R
!        ELSE
!          QSC_WAVE = 0.0D0
!        ENDIF

        !TODO ROTATION TO X AND Y DIRECTION
        
        !TODO, INCLUDE WAVE NON-LINEARITY

        !No suspended transport rate
        QSS%R(I) = 0.0D0


      ENDDO

!======================================================================!
!     SOLID DISCHARGE IS TRANSFORMED IN [kg/(m*s)]
!
      CALL OS('X=CX    ', X=QSC, C=XMVS)
!======================================================================!


      RETURN
      END SUBROUTINE BEDLOAD_VANRIJN1993