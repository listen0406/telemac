!                    **************************
                     SUBROUTINE BEDLOAD_CAMENEN
!                    **************************
!
     &(  NPOIN,DM,DENS,GRAV,AC,DSTAR,
     &   XMVS,XMVE,XWC,U2D,V2D,QSC,QSS)
!
!***********************************************************************
! GAIA   V9P2                                   21/07/20181
!***********************************************************************
!camenin and larson (2007) TRANSPORT FORMULATION.
! REF:
! Camenen, B. (2007). 
! A unified sediment transport formulation for coastal inlet application 
! (Vol. 7, No. 1). 
! [US Army Corps of Engineers, Engineer Research and Development Center], 
! Coastal and Hydraulics Laboratory.
!
! Note that the implementation was simplified. In particular, all cross
! shore processes are neglected. Therefore the phase lag is negelected.
! Further, the effect of the angle between waves and currents in not taken 
! into account. Also, the effect of wave breaking is not yet implemented.
! Finally it is assumed that the shear stresses calculated
! in GAIA can be used in this equation (the reports seem to use different
! equations for the drag coefficients. 
!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| DENS           |-->| RELATIVE DENSITY
!| DM             |-->| SEDIMENT GRAIN DIAMETER
!| DSTAR          |-->| NON-DIMENSIONAL DIAMETER
!| GRAV           |-->| ACCELERATION OF GRAVITY
!| AC             |-->| SHIELDS PARAMETER
!| NPOIN          |-->| NUMBER OF POINTS
!| XMVS           |-->| SEDIMENT DENSITY
!| XMVE           |-->| WATER DENSITY
!| XWC            |-->| SETTLING VELOCITY
!| U2D            |-->| U VELOCITY
!| V2D            |-->| C VELOCITY
!| QSC            |<->| BEDLOAD TRANSPORT RATE
!| QSS            |<->| SUSPENDED TRANSPORT RATE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_GAIA, ONLY: KARMAN,HN,PI,UW,THETAC,THETAW,
     & TOB,TOBW,FW,CF
      IMPLICIT NONE
      ! 2/ GLOBAL VARIABLES
      ! -------------------
      TYPE(BIEF_OBJ),   INTENT(IN)  :: U2D,V2D
      INTEGER,          INTENT(IN)  :: NPOIN
      DOUBLE PRECISION, INTENT(IN)  :: DENS,GRAV,DM,AC,XMVS,XMVE,XWC,
     & DSTAR
      TYPE(BIEF_OBJ),   INTENT(INOUT) :: QSC,QSS
      ! 3/ LOCAL VARIABLES
      ! ------------------
 
      INTEGER          :: I
      DOUBLE PRECISION :: AW,BW,X,Y,C1,C2,C3,C4,A1,A2
      DOUBLE PRECISION :: THETA_MEAN,THETA_MAX,
     & USTAR_C,USTAR_W,UMAG,SIGMA_C,SIGMA_W,EPS_C,EPS_W,EPS,
     & SIGMA,CW,CR,DTHETA
      
      
!======================================================================!
!======================================================================!
!                               PROGRAM                                !
!======================================================================!
!======================================================================!
 
      

      
      !  INITIAL PARAMERS
      C1    = SQRT(DENS*GRAV*DM**3)
      C2    = 1.D0/((XMVS-XMVE)*GRAV*DM)
      C3    = 3.5D-3*EXP(-0.3D0*DSTAR)
      DO I = 1, NPOIN
        !HYDRODYNAMICS
        UMAG = SQRT(U2D%R(I)**2+V2D%R(I)**2)
        USTAR_C = SQRT(TOB%R(I)/XMVE)
        USTAR_W = SQRT(TOBW%R(I)/XMVE)
        
        X = UMAG/MAX(UMAG+UW%R(I),1.D-6)
        Y = TOBW%R(I)/MAX(TOB%R(I)+TOBW%R(I),1.D-6)
        
        DTHETA = PI/180.D0*(THETAW%R(I)-THETAC%R(I))
        THETA_MAX  = C2*SQRT(TOB%R(I)**2+TOBW%R(I)**2 + 
     &     2.D0*TOB%R(I)*TOBW%R(I)*COS(DTHETA))
        CW = 1.D0+Y*(CF%R(I)/FW%R(I)-1.0D0) 
        THETA_MEAN  = C2*SQRT(TOB%R(I)**2+(CW*TOBW%R(I))**2 + 
     &     2.D0*TOB%R(I)*CW*TOBW%R(I)*COS(DTHETA))
        
        !DISSIPATION. CURRENT RELATED PART
        C4 = XWC/MAX(USTAR_C,1.D-6)
        A1 = 0.4D0
        A2 = 3.5D0
        CW = 1.D0/6.D0
        IF (C4.LE.1.D0) THEN
          SIGMA_C = A1+A2*SIN(0.5D0*PI*C4)**2
        ELSE
          SIGMA_C = 1.0D0+(A1+A2-1.D0)*SIN(0.5D0*PI/C4)**2
        ENDIF
        EPS_C = CW*SIGMA_C*KARMAN*HN%R(I)*USTAR_C  

        !DISSIPATION. WAVE RELATED PART       
        A1 = 0.15D0
        A2 = 1.5D0
        CW = 2.D0/(6.D0*PI)
        C4 = XWC/MAX(USTAR_W,1.D-6)
        IF (C4.LE.1.D0) THEN
          SIGMA_W = A1+A2*SIN(0.5D0*PI*C4)**2
        ELSE
          SIGMA_W = 1.0D0+(A1+A2-1.D0)*SIN(0.5D0*PI/C4)**2
        ENDIF
        EPS_W = CW*SIGMA_W*KARMAN*HN%R(I)*USTAR_W
        SIGMA = SIGMA_C*Y + SIGMA_W*(1.D0-Y)
        EPS = EPS_W+EPS_C
        
        !TODO INCLUDE BREAKING TERM         
        
        ! BEDLOAD TRANSPORT RATE   !
        !AW = 6.D0+6.D0*Y
        AW = 12.D0
        BW = 4.5D0
        QSC%R(I) = C1*AW*SQRT(THETA_MEAN)*THETA_MEAN*
     &   EXP(-AC/THETA_MAX)
      
        ! SUSPENDED TRANSPORT RATE !
        CR = C3*THETA_MEAN*EXP(-4.5D0*AC/THETA_MAX)
        QSS%R(I) = UMAG*CR*EPS/XWC*(1.D0-EXP(-XWC*HN%R(I)/EPS))
      ENDDO
!======================================================================!
!     SOLID DISCHARGE IS TRANSFORMED IN [kg/(m*s)]
!
      CALL OS('X=CX    ', X=QSC, C=XMVS)
      CALL OS('X=CX    ', X=QSS, C=XMVS)

!======================================================================!
      RETURN
      END SUBROUTINE BEDLOAD_CAMENEN