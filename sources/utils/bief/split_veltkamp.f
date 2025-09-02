!> @brief Split a scalar into high-order and low-order parts
!!        in order to compute scalar product and compute rounding error
!!        See subroutine TWOPROD
!!
!! @param[in]     A DOUBLE PRECISION SCALAR
!! @param[out]    X HIGH-ORDER PART
!! @param[out]    Y LOW-ORDER PART
      SUBROUTINE SPLIT_VELTKAMP
     &(A,X,Y)
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN)  :: A
      DOUBLE PRECISION, INTENT(OUT) :: X,Y
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION Z
      INTEGER CONSTANTE
!
!-----------------------------------------------------------------------
!
      CONSTANTE = 134217729 ! = 2**27+1
      Z = 0.D0
      Z = CONSTANTE*A
      X = Z-(Z-A)
      Y = A-X
!
!-----------------------------------------------------------------------
!
      RETURN
      END
