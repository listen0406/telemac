!> @brief BETWEEN OS AND OVD WHEN 2-DIMENSION VECTORS ARE INVOLVED.
!!
!! @param[in]     OP     STRING INDICATING THE OPERATION TO BE DONE
!! @param[in,out] X      RESULTING VECTOR
!! @param[in]     DIMX   SECOND DIMENSION OF X
!! @param[in]     Y      TO BE USED IN THE OPERATION
!! @param[in]     DIMY   SECOND DIMENSION OF Y
!! @param[in]     Z      TO BE USED IN THE OPERATION
!! @param[in]     DIMZ   SECOND DIMENSION OF Z
!! @param[in]     C      A GIVEN CONSTANT
!! @param[in]     DIM1   FIRST DIMENSION OF X, Y AND Z
!! @param[in]     NPOIN  SIZE OF VECTORS
!! @param[in]     IOPT   OPTION FOR DIVISIONS BY ZERO
!!                       1: NO TEST DONE (WILL CRASH IF DIVISION BY 0.).
!!                       2: INFINITE TERMS REPLACED BY CONSTANT INFINI.
!!                       3: STOP IF DIVISION BY ZERO.
!!                       4: DIVISIONS BY 0. REPLACED BY DIVISIONS/ZERO
!!                       ZERO BEING AN OPTIONAL ARGUMENT
!! @param[in]     INFINI VALUE TO PUT INSTEAD OF 1/0
!! @param[in]     ZERO   CRITERION FOR DIVISION BY ZERO
      SUBROUTINE OVD_2
     & ( OP , X , DIMX , Y , DIMY , Z , DIMZ , C , DIM1 , NPOIN ,
     &   IOPT , INFINI, ZERO )
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER,          INTENT(IN)    :: DIMX,DIMY,DIMZ,DIM1,NPOIN,IOPT
      DOUBLE PRECISION, INTENT(IN)    :: C,INFINI,ZERO
      CHARACTER(LEN=8), INTENT(IN)    :: OP
      DOUBLE PRECISION, INTENT(INOUT) :: X(DIM1,*)
      DOUBLE PRECISION, INTENT(IN)    :: Y(DIM1,*),Z(DIM1,*)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CALL OVD( OP , X(1,DIMX) , Y(1,DIMY) , Z(1,DIMZ) , C , NPOIN ,
     &          IOPT , INFINI , ZERO )
!
!-----------------------------------------------------------------------
!
      RETURN
      END
