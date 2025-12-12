!> @brief FINDS THE ROOT OF A SIXTH DEGREE POLYNOMIAL.
!!
!! @param[in]     X VALUE AT WHICH THE FUNCTION IS EVALUATED
      DOUBLE PRECISION FUNCTION FC1
     &(X)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
      DOUBLE PRECISION A0,A2,A3,A4,A6,CD,CG,X
      COMMON /ICOEC1/ CG,CD
!
!-----------------------------------------------------------------------
!
      A6 =  1.D0
      A4 = -9.D0*(CD**2)
      A3 = 16.D0*CG*(CD**2)
      A2 = -1.D0*(8.D0*(CG**2)*(CD**2)+CD**4)
      A0 = CD**6
!
      FC1 = A6*(X**6)+A4*(X**4)+A3*(X**3)+A2*(X**2)+A0
!
!-----------------------------------------------------------------------
!
      RETURN
      END

