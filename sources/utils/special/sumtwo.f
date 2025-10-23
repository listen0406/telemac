!> @brief Calculate the compensated sum of a vector of floating-point
!! numbers.
!!
!! @param[in]     N   Vector size
!! @param[in]     P   Vector of floating-point numbers
!! @param[out]    RES
      SUBROUTINE SUMTWO
     &(N,P,RES)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
      INTEGER ,INTENT(IN) ::N
      DOUBLE PRECISION, INTENT(IN) :: P(N)
      DOUBLE PRECISION, INTENT(OUT) :: RES
!
      DOUBLE PRECISION R(N)
      DOUBLE PRECISION TMP, TMP2
      INTEGER I
!
      RES=0.D0
      R=P
      DO I = 2 , N
        TMP = R(I)
        TMP2 = R(I-1)
        CALL TWOSUM1(TMP,R(I-1),R(I),TMP2)
      END DO
      DO I = 1 , N-1
        RES=RES+R(I)
      END DO
      RES=RES+R(N)
!
      END
!
!> @brief Implementation of the 2Sum algorithm.
!!
!! @details
!! Compute the exact round-off error in a floating-point addition
!! operation.
!!
!! @param[in]     A First floating-point number
!! @param[in]     B Second floating-point number
!! @param[out]    X Rounded sum
!! @param[out]    Y Exact error
      SUBROUTINE TWOSUM1(A,B,X,Y)
!
      DOUBLE PRECISION, INTENT(IN)  :: A,B
      DOUBLE PRECISION, INTENT(OUT) :: X,Y
      DOUBLE PRECISION Z, XOUT
      XOUT=A+B
      Z=XOUT-A
      Y=(A-(XOUT-Z))+(B-Z)
      X = XOUT
!
      END
