!                     *******************
                      SUBROUTINE VEGE_PSI
!                     *******************
!
     &(DENS,DCLA,TETAP)
!
!***********************************************************************
! GAIA
!***********************************************************************
!
!>@brief  User modification of the Shields parameter as a function of
!!        vegetation characteristics
!
!> The Shields number (tetap here) is modified via the flow intensity
!! parameter (psi) which is computed with the formula of Bonilla Porras
!! et al. (2021) for both emerged and submerged vegetation.
!! See also Jiaze Li PhD thesis (2022).
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_GAIA, ONLY: H_VEG,UNORM,MU,TOB,XMVE,D_VEG,
     &                             M_VEG,DEN_VEG,GRAV,NPOIN,HN
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ), INTENT(INOUT) :: TETAP
      DOUBLE PRECISION, INTENT(IN) :: DENS,DCLA
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
      DOUBLE PRECISION CONS,RATIO_VEG,KV,ETA_VEG,PART_S,PART_V
      DOUBLE PRECISION PSI_T,PSI_V,FACTOR,USTAR_T2
      DOUBLE PRECISION R_ED ! stem Reynolds
      DOUBLE PRECISION, PARAMETER :: KINE_VISCO = 1.307D-6 !kinematic viscosity at 10°
      DOUBLE PRECISION, PARAMETER :: CD=1.D0
!-------------------------------------------------------------------------------
      CONS = DENS*GRAV*DCLA
!------------------------------------------------------------------------------------
!
      DO I=1,NPOIN
!       Test on hn (gaia) not done: hn>hn_min all time
        IF (H_VEG%R(I).GT.0.D0.AND.UNORM%R(I).GT.0.D0) THEN
!         Ratio_veg to see if submerged (<1:submerged)
          RATIO_VEG = MIN(HN%R(I),H_VEG%R(I))/HN%R(I)
!         Sediment part based on tau + skin friction
          PART_S = MU%R(I)*TOB%R(I)/XMVE
!         Vegetation part based on drag force
          ETA_VEG = (1.D0-D_VEG%R(I)*SQRT(DBLE(M_VEG%I(I))))/
     &      (1.D0-D_VEG%R(I)*SQRT(DBLE(M_VEG%I(I)))*RATIO_VEG)
!
          PART_V = 0.5D0*CD*D_VEG%R(I)*M_VEG%I(I)
     &      *MIN(HN%R(I),H_VEG%R(I))*UNORM%R(I)**2
     &      *ETA_VEG**2*RATIO_VEG
!         Calculation of psi_total
          USTAR_T2 = PART_V+PART_S
          PSI_T = CONS/USTAR_T2
          R_ED = UNORM%R(I)*SQRT(RATIO_VEG)*D_VEG%R(I)/KINE_VISCO
!
          KV = 57.25D0*(RATIO_VEG**(0.91D0))/(R_ED**(0.041D0))
!
!         simplified formula: eps_v and exponent b are calibrated
!         to 1 and 0 on the basis of experimental data
!         (cf. gaia's user manual)
          FACTOR = 1.D0+KV*DEN_VEG%R(I)*HN%R(I)/D_VEG%R(I)
!
          PSI_V = PSI_T*FACTOR
!
          TETAP%R(I) = 1.D0/PSI_V
!
        ENDIF
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
