!> @brief GIVES THE VALUE OF VELOCITY ALONG X AT SOURCES.
!!        ALLOWS TO DEFINE VELOCITIES THAT ARE VARIABLE IN
!!        TIME AND IN THE VERTICAL.
!!
!! @param[in]     I    NUMBER OF THE SOURCE
!! @param[in]     TIME TIME
      DOUBLE PRECISION FUNCTION VUSCE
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
!
      VUSCE = USCE(I)
!
      CALL USER_VUSCE(VUSCE, TIME, I)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
