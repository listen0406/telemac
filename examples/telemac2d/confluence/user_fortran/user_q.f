!> @brief USER PRESCRIBES THE DISCHARGE FOR FLOW IMPOSED
!!        LIQUID BOUNDARIES.
!!
!! @param[in]     I NUMBER OF THE LIQUID BOUNDARY
!! @param[in,out] Q DISCHARGE VALUE
      SUBROUTINE USER_Q
     &(I, Q)
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC2D
      USE INTERFACE_TELEMAC2D, EX_USER_Q => USER_Q, EX_Q => Q
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER         , INTENT(IN) :: I
      DOUBLE PRECISION, INTENT(INOUT) :: Q
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      Q = DEBIT(I) * MIN( AT/10.D0 , 1.D0 )
!
!-----------------------------------------------------------------------
!
      RETURN
      END
