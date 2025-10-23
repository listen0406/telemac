!> @brief COMPUTES THE REFERENCE DEPTH FOR THE BOUSSINESQ
!!        EQUATIONS. BY DEFAULT THIS IS THE INITIAL DEPTH.
!!
!! @note THIS SUBROUTINE CAN BE USER-MODIFIED.
!!       FOR EXAMPLE IT CAN BE A LINEARISED DEPTH.
!!       TO GET BACK TO SAINT-VENANT, CAN HAVE H0 = 0.
      SUBROUTINE HREF
!
      USE BIEF
      USE DECLARATIONS_TELEMAC2D
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!-----------------------------------------------------------------------
!
      CALL OS('X=Y     ' , X=H0, Y=H)
      CALL USER_HREF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
