!> @brief BUILDS THE MASS MATRIX FOR P1 SEGMENTS.
!!
!! @verbatim
!!    COMPUTES THE COEFFICIENTS OF THE FOLLOWING MATRIX:
!!                              /
!!                    A    =   /  (P *P )*J(X,Y) DX
!!                     I J    /L    I  J
!!    BY ELEMENTARY CELL
!!    J(X,Y) : JACOBIAN OF THE ISOPARAMETRIC TRANSFORMATION
!! @endverbatim
!!
!! @warning THE JACOBIAN MUST BE POSITIVE
!!
!! @param[in,out] A11    ELEMENT (1,1) OF THE MATRIX
!! @param[in,out] A12    ELEMENT (1,2) OF THE MATRIX
!! @param[in,out] A22    ELEMENT (2,2) OF THE MATRIX
!! @param[in]     XMUL   MULTIPLICATION FACTOR
!! @param[in]     LGSEG  LENGTH OF SEGMENTS
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
      SUBROUTINE MT01OO
     &(A11,A12,A22,XMUL,LGSEG,NELEM,NELMAX)
!
      USE BIEF, EX_MT01OO => MT01OO
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NELEM,NELMAX
!
      DOUBLE PRECISION, INTENT(INOUT) :: A11(NELMAX),A12(NELMAX)
      DOUBLE PRECISION, INTENT(INOUT) :: A22(NELMAX)
      DOUBLE PRECISION, INTENT(IN)    :: LGSEG(NELMAX)
!
      DOUBLE PRECISION, INTENT(IN) :: XMUL
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM
      DOUBLE PRECISION XSUR6,DET1
!
!-----------------------------------------------------------------------
!
      XSUR6  = XMUL/6.D0
!
!-----------------------------------------------------------------------
!
      DO IELEM = 1 , NELEM
!
        DET1 = LGSEG(IELEM) * XSUR6
        A11(IELEM) = DET1 + DET1
        A12(IELEM) = DET1
        A22(IELEM) = DET1 + DET1
!
      ENDDO ! IELEM
!
!-----------------------------------------------------------------------
!
      RETURN
      END
