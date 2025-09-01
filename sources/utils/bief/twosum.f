!> @brief SCALAR SUM AND CALCULATE ROUNDING ERROR.
!!
!! @param[in]     A DOUBLE PRECISION SCALAR
!! @param[in]     B DOUBLE PRECISION SCALAR
!! @param[out]    X DOUBLE PRECISION SUM RESULT
!! @param[out]    Y DOUBLE PRECISION ROUNDING ERROR
      SUBROUTINE TWOSUM
     &(A,B,X,Y)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN)  :: A,B
      DOUBLE PRECISION, INTENT(OUT) :: X,Y
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION Z, XOUT
!
!-----------------------------------------------------------------------
!
        XOUT=A+B
        Z=XOUT-A
        Y=(A-(XOUT-Z))+(B-Z)
        X = XOUT
!
!
!-----------------------------------------------------------------------
!
      END
