!> @brief INITIALISES FIRST AND FINAL TIMESTEPS FOR THE LAGRANGIAN DRIFTS.
!!
!! @warning TWO DRIFTS CANNOT COMPLETE IN THE SAME TIMESTEP (ONLY THE 1ST WILL BE WRITTEN TO FILE)
!!
!! @warning THE RESULTS MUST BE SAVED BETWEEN TWO DRIFT COMPUTATION ENDS
!!
!! @param[in]     NLAG   NUMBER OF LAGRANGIAN DRIFTS
!! @param[in,out] DEBLAG TIME STEP AT THE BEGINNING
!! @param[in,out] FINLAG TIME STEP AT THE END
      SUBROUTINE LAGRAN
     &(NLAG,DEBLAG,FINLAG)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)    :: NLAG
      INTEGER, INTENT(INOUT) :: DEBLAG(NLAG) , FINLAG(NLAG)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!-----------------------------------------------------------------------
!
      CALL USER_LAGRAN(NLAG,DEBLAG,FINLAG)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
