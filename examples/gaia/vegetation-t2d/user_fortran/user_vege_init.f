!                   *************************
                    SUBROUTINE USER_VEGE_INIT
!                   *************************
!
!***********************************************************************
! GAIA
!***********************************************************************
!>@brief  Subroutine to initialize vegetation parameters (variable in
!!        space) to include effects of vegetation into solid transport
!!        according to the formula of Armanini and Cavedon (2019)
!!        and Bonilla Porras (2021). See also Jiaze Li PhD thesis
!!        (2022).
!
!> Vegetation parameters are: effective plants height, plants stem
!! diameter, number of stems per unit area, areal density of plants.
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_GAIA
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IPOIN
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     REMOVE THIS RETURN IF YOU WANT TO ENTER INTO THIS USER SUBROUTINE
      !IF (.TRUE.) RETURN
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!======================================================================!
!
!     EXAMPLE : HOW TO DEFINE DIFFERENT PARAMETERS FOR DIFFERENT
!               VEGETATION ZONES.
!               IMPORTANT: VEGETATION PARAMETERS NEED TO BE SET TO ZERO
!               IN ZONES WITHOUT VEGETATION
!
      IF (.TRUE.) THEN
!       3 VEGETATION ZONES
        DO IPOIN=1,NPOIN
          IF(X(IPOIN).LE.0.825D0) THEN
            H_VEG%R(IPOIN) = 0.0D0
            D_VEG%R(IPOIN) = 0.0D0
            M_VEG%I(IPOIN) = 0
            DEN_VEG%R(IPOIN) = 0.0D0
          ELSEIF(X(IPOIN).GE.0.825D0.AND.X(IPOIN).LT.4.825D0) THEN
            H_VEG%R(IPOIN) = 10.D0
            D_VEG%R(IPOIN) = 0.01D0
            M_VEG%I(IPOIN) = 200
            DEN_VEG%R(IPOIN) = 0.0157D0
          ELSEIF(X(IPOIN).GE.4.825D0.AND.X(IPOIN).LT.8.375D0) THEN
            H_VEG%R(IPOIN) = 10.D0
            D_VEG%R(IPOIN) = 0.01D0
            M_VEG%I(IPOIN) = 100
            DEN_VEG%R(IPOIN) = 0.0073D0
          ELSEIF(X(IPOIN).GE.8.375D0.AND.X(IPOIN).LT.11.875D0) THEN
            H_VEG%R(IPOIN) = 10.D0
            D_VEG%R(IPOIN) = 0.01D0
            M_VEG%I(IPOIN) = 50
            DEN_VEG%R(IPOIN) = 0.0039D0
          ELSE
            H_VEG%R(IPOIN) = 0.D0
            D_VEG%R(IPOIN) = 0.D0
            M_VEG%I(IPOIN) = 0
            DEN_VEG%R(IPOIN) = 0.D0
          ENDIF
        ENDDO
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
