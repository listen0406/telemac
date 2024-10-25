!                     **********************************
                      SUBROUTINE SUSPENSION_VANRIJN_GAIA
!                     **********************************
!
     &(DCLA,TAUP,NPOIN,GRAV,XMVE,XMVS,VCE,ZERO,AC,CSTAEQ,ZREF,
     & RATIO_TOCE)
!
!***********************************************************************
! GAIA
!***********************************************************************
!
!>@todo Add brief
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param[in]     DCLA       Sediment diameter for each class
!>@param[in]     TAUP       Shear stress modified by skin friction
!>@param[in]     NPOIN      Number of points
!>@param[in]     GRAV       Acceleration of gravity
!>@param[in]     XMVE       Fluid density
!>@param[in]     XMVS       Sediment density
!>@param[in]     VCE        Water viscosity
!>@param[in]     ZERO       Parameter used for clipping variables or
!!                          testing values against zero
!>@param[in,out] AC         Critical shields parameter
!>@param[in]     CSTAEQ     Sediment equilibrium concentration
!>@param[in]     ZREF       Reference elevation
!>@param[in]     RATIO_TOCE Ratio between critical shear stress of
!!                          pure sediment and mixed sediment in the
!!                          same layer
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_GAIA, ONLY: xwc,hn
      USE DECLARATIONS_TELEMAC3D, only: z,ipbot,uetcar
      IMPLICIT NONE
!
      ! 2/ GLOBAL VARIABLES
      ! -------------------
      TYPE(BIEF_OBJ),   INTENT(IN)    ::  TAUP,ZREF
      INTEGER,          INTENT(IN)    :: NPOIN
      DOUBLE PRECISION, INTENT(IN)    ::  GRAV,  XMVE, XMVS,VCE
      DOUBLE PRECISION, INTENT(IN)    :: ZERO,AC,DCLA
      TYPE(BIEF_OBJ),   INTENT(INOUT) :: CSTAEQ
      TYPE(BIEF_OBJ),   INTENT(IN)    :: RATIO_TOCE
!
      ! 3/ LOCAL VARIABLES
      ! ------------------
      INTEGER            :: I
      DOUBLE PRECISION   ::  TAUC,AUX,DSTAR,DENS
      integer :: i1
      double precision :: rouse,csr,za,rouse_z
!
!======================================================================!
!======================================================================!
!                               PROGRAMME                              !
!======================================================================!
!======================================================================!
!
      ! ******************************** !
      !    I - CRITICAL SHIELD PARAMETER !
      ! ******************************** !
!
!
      DO I=1,NPOIN
!
! ****************** !
! II - SKIN FRICTION !
! ****************** !
!
!        TOCE IS MODIFIED IN TOCE_MIX : TOCE_MIX=TOCE_SAND*RATIO_TOCE
!        WE CAN APPLICATE DIRECTLY THIS RATIO ON TAUC
!        (ratio_toce=1 if no mud)
!        why recalculate TAUC?? and not use TOCE
!        TAUC = AC * GRAV*(XMVS-XMVE)*DCLA
        TAUC = AC * GRAV*(XMVS-XMVE)*DCLA*RATIO_TOCE%R(I)
        DENS  = (XMVS - XMVE )/ XMVE
        DSTAR = DCLA*(GRAV*DENS/VCE**2)**(1.D0/3.D0)
!
! ***************** !
! IV - EROSION FLUX !
! ***************** !
! Concentration increased by AVA because it is assumed
! that it is computed only with one class of sediment
!
        IF(DSTAR.LE.ZERO) THEN
          WRITE(LU,*) 'ERROR SUSPENSION_VANRIJN_GAIA'
          CALL PLANTE(1)
          STOP
        ENDIF
        AUX=(TAUP%R(I)-TAUC)/TAUC
        IF(AUX.GT.ZERO) THEN
          CSTAEQ%R(I)=0.015*DCLA*SQRT(AUX**3)/(ZREF%R(I)*DSTAR**0.3D0)
        ELSE
          CSTAEQ%R(I) = 0.D0
        ENDIF
!
!TBE->correct ref conc so it represents concentration at plane 1
      I1=i+ipbot%I(i)*NPOIN
! n.b. using XWC(1) at the moment...needs the actual class number
      ROUSE=min(XWC(1) / (0.4*MAX(SQRT(UETCAR%R(i)),0.D0)),2.5D0) ! need Karman variable
      ZA=(Z(I1+NPOIN)-Z(I1))/EXP(1.D0) !height between plance 1 and 2: could use fac=4.D0 instead of exp(1.0)?
      ROUSE_Z=ZA/(HN%R(i)-ZA)*(HN%R(i)-ZREF%R(i))/ZREF%R(i)
      csr=max(ROUSE_Z**(ROUSE),1.e-6)
      CSTAEQ%R(I)=CSTAEQ%R(I)/csr

!------------  in kg/m3
        CSTAEQ%R(I) = XMVS*CSTAEQ%R(I)
!
      ENDDO
!
!======================================================================!
!======================================================================!
!======================================================================!
!
      RETURN
      END
