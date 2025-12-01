!> @brief BUILDS THE MASS MATRIX FOR P1 TRIANGLES.
!!
!! @verbatim
!!    COMPUTES THE COEFFICIENTS OF THE FOLLOWING MATRIX:
!!                                 /
!!                    A    = XMUL /  (P *P )*J(X,Y) DXDY
!!                     I J       /S    I  J
!!    BY ELEMENTARY CELL
!!    J(X,Y): JACOBIAN OF THE ISOPARAMETRIC TRANSFORMATION
!! @endverbatim
!!
!! @warning THE JACOBIAN MUST BE POSITIVE
!!
!! @param[in,out] A11    ELEMENT (1,1) OF THE MATRIX
!! @param[in,out] A12    ELEMENT (1,2) OF THE MATRIX
!! @param[in,out] A13    ELEMENT (1,3) OF THE MATRIX
!! @param[in,out] A22    ELEMENT (2,2) OF THE MATRIX
!! @param[in,out] A23    ELEMENT (2,3) OF THE MATRIX
!! @param[in,out] A33    ELEMENT (3,3) OF THE MATRIX
!! @param[in]     XMUL   MULTIPLICATION FACTOR
!! @param[in]     SURFAC AREA OF TRIANGLES
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
      SUBROUTINE MT01AA
     &( A11 , A12 , A13 ,
     &        A22 , A23 ,
     &              A33 ,
     &  XMUL,SURFAC,NELEM,NELMAX)
!
      USE BIEF, EX_MT01AA => MT01AA
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NELEM,NELMAX
!
      DOUBLE PRECISION, INTENT(INOUT) :: A11(*),A12(*),A13(*)
      DOUBLE PRECISION, INTENT(INOUT) ::        A22(*),A23(*)
      DOUBLE PRECISION, INTENT(INOUT) ::               A33(*)
!
      DOUBLE PRECISION, INTENT(IN) :: XMUL
      DOUBLE PRECISION, INTENT(IN) :: SURFAC(NELMAX)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     DECLARATIONS SPECIFIC TO THIS SUBROUTINE
!
      INTEGER IELEM
      DOUBLE PRECISION SUR12,DET
!
!=======================================================================
!
      SUR12 = XMUL/12.D0
!
!-----------------------------------------------------------------------
!
!   LOOP ON THE ELEMENTS
!
      DO IELEM = 1 , NELEM
!
      DET = SURFAC(IELEM) * SUR12
!
!  ELEMENTS OFF THE DIAGONAL
!
      A12(IELEM) = DET
      A13(IELEM) = DET
      A23(IELEM) = DET
!
!  DIAGONAL TERMS
!
      A11(IELEM) = DET + DET
      A22(IELEM) = DET + DET
      A33(IELEM) = DET + DET
!
!   END OF THE LOOP ON THE ELEMENTS
!
      ENDDO ! IELEM
!
!-----------------------------------------------------------------------
!
      RETURN
      END
