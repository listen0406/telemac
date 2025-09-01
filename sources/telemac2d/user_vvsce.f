!> @brief GIVES THE VALUE OF VELOCITY ALONG Y AT SOURCES.
!!        ALLOWS TO DEFINE VELOCITIES THAT ARE VARIABLE IN
!!        TIME AND IN THE VERTICAL.
!!
!! @param[in,out] VVSCE VELOCITY VALUE
!! @param[in]     TIME  TIME
!! @param[in]     I     NUMBER OF THE SOURCE
      SUBROUTINE USER_VVSCE
     &(VVSCE, TIME , I )
!
      USE BIEF
      USE DECLARATIONS_TELEMAC2D
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN) :: TIME
      INTEGER         , INTENT(IN) :: I
      DOUBLE PRECISION, INTENT(INOUT) :: VVSCE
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
