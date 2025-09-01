!> @brief ADDS THE DRAG FORCE OF VERTICAL STRUCTURES IN THE
!!        MOMENTUM EQUATION.
!!
!! @verbatim
!!  FU IS THEN USED IN THE EQUATION AS FOLLOWS :
!!  DU/DT + U GRAD(U) = - G * GRAD(FREE SURFACE) +..... + FU_IMP * U
!!  AND THE TERM FU_IMP * U IS TREATED IMPLICITLY.
!! @endverbatim
!!
!! @warning USER SUBROUTINE
!!
!! @param[in,out] FUDRAG DRAG FORCE ALONG X
!! @param[in,out] FVDRAG DRAG FORCE ALONG Y
      SUBROUTINE DRAGFO
     &(FUDRAG,FVDRAG)
!
      USE BIEF
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ), INTENT(INOUT) :: FUDRAG,FVDRAG
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!-----------------------------------------------------------------------
!
      CALL USER_DRAGFO(FUDRAG,FVDRAG)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
