!                 ***********************************
                  SUBROUTINE GAIA_WAVE_TURBULENCE
!                 ***********************************
!
     &  ()
!
!***********************************************************************
! GAIA
!***********************************************************************
!
!>@brief Computation of breaking induced turbulence
!> Gerasimos Kolokythas (ACTEA)
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE INTERFACE_GAIA,
     & EX_SUSPENSION_SANDFLOW => SUSPENSION_SANDFLOW_GAIA
      USE BIEF
      USE DECLARATIONS_GAIA, ONLY: HOULE,HN,SURF_ENG,SURF_DIS,TW,PI,
     & NPOIN, KB, WTURB, SURFROL_GAIA
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!     GLOBAL VARIABLES
!      -------------------

!
!     LOCAL VARIABLES
!     ------------------
      INTEGER            :: I
      DOUBLE PRECISION   :: CW,KAPPA
      DOUBLE PRECISION, PARAMETER :: TWOTHIRD = (2.D0/3.D0)

      INTRINSIC MAX
      DOUBLE PRECISION, PARAMETER :: HMIN = 0.01D0
      DOUBLE PRECISION, PARAMETER :: EPS1 = 0.001D0
      DOUBLE PRECISION, PARAMETER :: EPS2 = 1.0D-6

      !TODO ADD TO .CAS FILE
!======================================================================!
!======================================================================!
!                               PROGRAMME                              !
!======================================================================!
!======================================================================!
!
!-----------------------------------------------------

      IF (HOULE.AND.SURFROL_GAIA) THEN
        DO I=1,NPOIN
          IF(WTURB.EQ.1)THEN
            CALL WNSCOU(KAPPA,(1.D0/TW%R(I)),HN%R(I))
            CW = MAX(2.*PI/(KAPPA*TW%R(I)),EPS1)
            KB%R(I)=SURF_DIS%R(I)**TWOTHIRD/
     &           (EXP(MAX(HN%R(I),HMIN)/
     &            MAX(SQRT(2.D0*SURF_ENG%R(I)*
     &           TW%R(I)/CW),EPS2))-1.D0)
          ELSE
            KB%R(I)=0.D0
          ENDIF
        ENDDO
      ENDIF

!======================================================================!
      RETURN
      END SUBROUTINE GAIA_WAVE_TURBULENCE
