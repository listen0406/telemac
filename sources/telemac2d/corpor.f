!> @brief DEPRECATED USE USER_CORPOR INSTEAD KEPT FOR RETRO
!!        COMPATIBILITY
!!
!! @param[in,out] POROS POROSITY TO BE MODIFIED.
      SUBROUTINE CORPOR
     &(POROS)
!
      USE BIEF
      USE DECLARATIONS_TELEMAC2D
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ), INTENT(INOUT) :: POROS
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!-----------------------------------------------------------------------
!
      CALL USER_CORPOR(POROS)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
