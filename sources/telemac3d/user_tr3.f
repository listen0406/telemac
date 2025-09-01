!> @brief PRESCRIBES THE TRACER  FOR TRACER IMPOSED
!!        LIQUID BOUNDARIES.
!!
!! @param[in,out] TR3
!! @param[in]     I     LIQUID BOUNDARY NUMBER
!! @param[in]     ITRAC TRACER NUMBER
!! @param[in]     N     GLOBAL NUMBER OF POINT
!!                      IN PARALLEL NUMBER OF POINT IN ORIGINAL MESH
!! @param[in]     TIME  TIME OF TIME STEP
!! @param[in]     ENTET LOGICAL, IF YES INFORMATION IS PRINTED
      SUBROUTINE USER_TR3
     &( TR3, I , ITRAC , N , TIME , ENTET )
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
      DOUBLE PRECISION, INTENT(INOUT) :: TR3
      INTEGER, INTENT(IN)          :: I,ITRAC,N
      DOUBLE PRECISION, INTENT(IN) :: TIME
      LOGICAL, INTENT(IN)          :: ENTET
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
