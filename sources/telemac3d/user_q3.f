!> @brief PRESCRIBES THE DISCHARGE FOR FLOW IMPOSED
!!        LIQUID BOUNDARIES.
!!
!! @param[in,out] Q3
!! @param[in]     I     NUMBER OF THE LIQUID BOUNDARY
!! @param[in]     TIME  TIME OF TIME STEP
!! @param[in]     ENTET IF YES, LISTING PRINTOUTS ALLOWED
      SUBROUTINE USER_Q3
     &( Q3, I , TIME , ENTET )
!
      USE DECLARATIONS_SPECIAL
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC3D
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION , INTENT(INOUT) :: Q3
      INTEGER          , INTENT(IN) :: I
      DOUBLE PRECISION , INTENT(IN) :: TIME
      LOGICAL          , INTENT(IN) :: ENTET
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!-----------------------------------------------------------------------
!
!
!-----------------------------------------------------------------------
!
      RETURN
      END
