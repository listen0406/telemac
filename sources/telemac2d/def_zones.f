!> @brief DEPRECATED USE USER_DEF_ZONES INSTEAD KEPT FOR RETOR
!!        COMPATIBILITY
      SUBROUTINE DEF_ZONES
!
      USE BIEF
      USE DECLARATIONS_TELEMAC2D
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      ! USER FUNTION
      CALL USER_DEF_ZONES
!
!-----------------------------------------------------------------------
!
      RETURN
      END
