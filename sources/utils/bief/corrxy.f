!> @brief MODIFIES THE COORDINATES OF THE POINTS IN THE MESH.
!!
!! @warning DO NOT PERFORM ROTATIONS AS IT WILL CHANGE
!!          THE NUMBERING OF THE LIQUID BOUNDARIES
!!
!! @param[in,out] X     ABSCISSAE OF THE MESH POINTS
!! @param[in,out] Y     ORDINATES OF THE MESH POINTS
!! @param[in]     NPOIN NUMBER OF MESH POINTS
      SUBROUTINE CORRXY
     & (X,Y,NPOIN)
!
      USE BIEF, EX_CORRXY => CORRXY
!
!     OTHER DATA ARE AVAILABLE WITH THE DECLARATIONS OF EACH PROGRAM
!
!     USE DECLARATIONS_TELEMAC2D
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPOIN
      DOUBLE PRECISION, INTENT(INOUT) :: X(NPOIN),Y(NPOIN)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!-----------------------------------------------------------------------
!
      CALL USER_CORRXY(X,Y,NPOIN)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
