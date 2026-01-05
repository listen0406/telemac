!> @brief Computation of wave breaking induced turbulence
      SUBROUTINE GAIA_WAVE_TURBULENCE
     &  ()

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_GAIA, ONLY: HOULE,HN,SURF_ENG,SURF_DIS,TW,PI,
     & NPOIN,KB,WTURB,HMIN,UW
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!     GLOBAL VARIABLES
!      -------------------

!
!     LOCAL VARIABLES
!     ------------------
      INTEGER            :: I
      DOUBLE PRECISION   :: CW,KAPPA,TMP1,TMP2
      DOUBLE PRECISION, PARAMETER :: TWOTHIRD = (2.D0/3.D0)

      INTRINSIC MAX
      DOUBLE PRECISION, PARAMETER :: EPS1 = 0.001D0
      DOUBLE PRECISION, PARAMETER :: EPS2 = 1.0D-6

!======================================================================!
!======================================================================!
!                               PROGRAMME                              !
!======================================================================!
!======================================================================!
!
!-----------------------------------------------------

      IF (WTURB.EQ.1) THEN
        DO I=1,NPOIN
          CALL WNSCOU(KAPPA,(1.D0/TW%R(I)),HN%R(I))
          CW = MAX(2.D0*PI/(KAPPA*TW%R(I)),EPS1)
          TMP1 = MAX(HN%R(I),HMIN)/
     &       MAX(SQRT(2.D0*SURF_ENG%R(I)*TW%R(I)/CW),EPS2)
          !1/(exp(x)-1) is written as  exp(-x)/(1-exp(-x)) for better 
          !numeric properties (
          TMP2 = EXP(-TMP1)/(1.D0-EXP(-TMP1))
          KB%R(I)=SURF_DIS%R(I)**TWOTHIRD*TMP2
          UW%R(I)=SQRT(UW%R(I)**2+1.45D0*KB%R(I))
        ENDDO
      ELSE
        CALL OS('X=0     ',X=KB)
      ENDIF

!======================================================================!
      RETURN
      END SUBROUTINE GAIA_WAVE_TURBULENCE
