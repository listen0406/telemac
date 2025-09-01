!> @brief BETWEEN OS AND OV WHEN 2-DIMENSION VECTORS ARE INVOLVED.
!!
!! @param[in]     OP    STRING INDICATING THE OPERATION TO BE DONE
!! @param[in,out] X     RESULTING VECTOR
!! @param[in]     DIMX  SECOND DIMENSION OF X
!! @param[in]     Y     TO BE USED IN THE OPERATION
!! @param[in]     DIMY  SECOND DIMENSION OF Y
!! @param[in]     Z     TO BE USED IN THE OPERATION
!! @param[in]     DIMZ  SECOND DIMENSION OF Z
!! @param[in]     C     A GIVEN CONSTANT
!! @param[in]     DIM1  FIRST DIMENSION OF X, Y AND Z
!! @param[in]     NPOIN SIZE OF VECTORS
      SUBROUTINE OV_2
     & ( OP , X , DIMX , Y , DIMY , Z , DIMZ , C , DIM1 , NPOIN )
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER,          INTENT(IN)    :: DIMX,DIMY,DIMZ,DIM1,NPOIN
      DOUBLE PRECISION, INTENT(IN)    :: C
      CHARACTER(LEN=8), INTENT(IN)    :: OP
      DOUBLE PRECISION, INTENT(INOUT) :: X(DIM1,*)
      DOUBLE PRECISION, INTENT(IN)    :: Y(DIM1,*),Z(DIM1,*)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CALL OV(OP, X(1,DIMX), Y(1,DIMY), Z(1,DIMZ), C, NPOIN)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
