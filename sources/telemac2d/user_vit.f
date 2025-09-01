!> @brief PRESCRIBES THE VELOCITY FOR VEL IMPOSED LIQUID BOUNDARIES.
!!
!! @param[in,out] VIT_VAL
!! @param[in]     I       NUMBER OF LIQUID BOUNDARY
!! @param[in]     N       GLOBAL NUMBER OF POINT
!!                        IN PARALLEL NUMBER IN THE ORIGINAL MESH
      SUBROUTINE USER_VIT
     &( VIT_VAL, I, N )
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC2D
      USE INTERFACE_TELEMAC2D, EX_USER_VIT => USER_VIT
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(INOUT) :: VIT_VAL
      INTEGER, INTENT(IN) :: I, N
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!-----------------------------------------------------------------------
!
      RETURN
      END
