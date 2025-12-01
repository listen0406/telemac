!> @brief PRESCRIBES THE VELOCITY FOR VEL IMPOSED
!!        LIQUID BOUNDARIES.
!!
!! @param[in,out] VIT3
!! @param[in]     I     NUMBER OF LIQUID BOUNDARY
!! @param[in]     TIME  TIME OF TIME STEP
!! @param[in]     N     GLOBAL NUMBER OF POINT
!!                      IN PARALLEL NUMBER OF POINT IN ORIGINAL MESH
!! @param[in]     ENTET LOGICAL, IF YES INFORMATION IS PRINTED
      SUBROUTINE USER_VIT3
     &( VIT3, I , TIME , N , ENTET )
!
      USE DECLARATIONS_SPECIAL
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC3D
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION , INTENT(INOUT) :: VIT3
      INTEGER          , INTENT(IN) :: I,N
      DOUBLE PRECISION , INTENT(IN) :: TIME
      LOGICAL          , INTENT(IN) :: ENTET
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!-----------------------------------------------------------------------
!
!
!-----------------------------------------------------------------------
!
      RETURN
      END

