!> @brief MODIFIES THE LATITUDE OF THE POINTS IN THE MESH.
!!        CASE.
      SUBROUTINE CORLAT
!
      USE BIEF, EX_CORLAT => CORLAT
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!-----------------------------------------------------------------------
!
      CALL USER_CORLAT
!
!-----------------------------------------------------------------------
!
      RETURN
      END
