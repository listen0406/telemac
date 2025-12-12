!> @brief USER INITIALISES VELOCITY
      SUBROUTINE USER_CONDI3D_UVW
!
      USE BIEF
      USE INTERFACE_TELEMAC3D, EX_USER_CONDI3D_UVW => USER_CONDI3D_UVW
      USE DECLARATIONS_TELEMAC3D
!
      IMPLICIT NONE
!
!-----------------------------------------------------------------------
!
!
!-----------------------------------------------------------------------
!
      CALL OS('X=C     ', X=U, C=0.05D0)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
