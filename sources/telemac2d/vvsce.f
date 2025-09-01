!> @brief GIVES THE VALUE OF VELOCITY ALONG Y AT SOURCES.
!!        ALLOWS TO DEFINE VELOCITIES THAT ARE VARIABLE IN
!!        TIME AND IN THE VERTICAL.
!!
!! @param[in]     I    NUMBER OF THE SOURCE
!! @param[in]     TIME TIME
      DOUBLE PRECISION FUNCTION VVSCE
     &( TIME , I )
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
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      VVSCE = VSCE(I)

      CALL USER_VVSCE(VVSCE, TIME, I)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
