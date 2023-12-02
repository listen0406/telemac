!               ************************
                SUBROUTINE BEDLOAD_ENGEL
!               ************************
!
     &(TOB,CF,DENS,GRAV,DCLA,XMVE,TETA,QSC,XMVS)
!
!***********************************************************************
! GAIA   V7P3                                   10/01/2018
!***********************************************************************
!
!>@brief Engelund-Hansen bedload transport formulation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param[in]     CF   Quadratic friction coefficient
!>@param[in]     DENS Relative density of sediment
!>@param[in]     DCLA  Sediment grain diameter
!>@param[in]     GRAV Acceleration of gravity
!>@param[in,out] QSC  Bed load transport rate
!>@param[in,out] TETA Dimensionless bed shear stress
!>@param[in]     TOB  Bed shear stress (total friction)
!>@param[in]     XMVE Fluid density
!>@param[in]     XMVS Sediment density
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE INTERFACE_GAIA, EX_BEDLOAD_ENGEL => BEDLOAD_ENGEL
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_GAIA, ONLY : HOULE,T4,TOBW
      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ),   INTENT(IN)    :: TOB, CF
      DOUBLE PRECISION, INTENT(IN)    :: DENS, GRAV, DCLA, XMVE, XMVS
      TYPE(BIEF_OBJ),   INTENT(INOUT) :: TETA ! WORK ARRAY T1
      TYPE(BIEF_OBJ),   INTENT(INOUT) :: QSC
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
      DOUBLE PRECISION :: CENGEL, C1
!
!======================================================================!
!                               PROGRAM                                !
!======================================================================!
!
      C1 = 1.D0/(DENS*XMVE*GRAV*DCLA)
!     WARNING: THE COEFFICIENT 0.1 (AND NOT 0.05) IN CENGEL IS RELATED 
!     TO THE FORMULATION USED FOR CF IN TELEMAC WHICH ALLOWS TO RECOVER
!     RIGHT VALUES FOR QSC FORMULA
      CENGEL = 0.1D0*SQRT(DENS*GRAV*DCLA**3)
!     CALL OS('X=CY    ', X=TETA, Y=TOB , C=C1)
!     CALL OS('X=Y**C  ', X=TETA, Y=TETA, C=5.D0/2.D0)
!
!     CALL OS('X=+(Y,C)', X=QSC , Y=CF  , C=1.D-06)
!     CALL OS('X=1/Y   ', X=QSC , Y=QSC)
!     CALL OS('X=CXY   ', X=QSC , Y=TETA, C=CENGEL)
      IF (HOULE) THEN
        !combined shear stress in T4.
        !according to adaptation of Swart, use Bijkers equation
        CALL OS('X=CY    ', X=T4, Y=TOBW, C= 0.5D0)
        CALL OS('X=X+Y   ', X=T4, Y=TOB)
        DO I=1,QSC%DIM1
          QSC%R(I)=CENGEL*(C1**2.5)*(T4%R(I)**2)*
     &     SQRT(TOB%R(I))/MAX(CF%R(I),1.D-6)
        ENDDO
      ELSE
        DO I=1,QSC%DIM1
!       TOTAL NON DIMENSIONAL STRESS = SQRT(C1*TOB%R(I))**5
!       BEDLOAD TRANSPORT
          QSC%R(I)=CENGEL*SQRT(C1*TOB%R(I))**5/MAX(CF%R(I),1.D-6)
        ENDDO
      ENDIF
!
!     SOLID DISCHARGE IS TRANSFORMED IN [kg/(m*s)]
!
      CALL OS('X=CX    ', X=QSC, C=XMVS)
!======================================================================
!
      RETURN
      END
