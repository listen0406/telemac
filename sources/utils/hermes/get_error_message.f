!> @brief Returns the error message from declarations_special
!!
!! @param[out]    MESSAGE The error message
      SUBROUTINE GET_ERROR_MESSAGE
     &(MESSAGE)
!
      USE DECLARATIONS_SPECIAL, ONLY : ERROR_MESSAGE
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=200), INTENT(OUT) :: MESSAGE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!-----------------------------------------------------------------------
!
      MESSAGE = ERROR_MESSAGE
!
!-----------------------------------------------------------------------
!

      END SUBROUTINE
