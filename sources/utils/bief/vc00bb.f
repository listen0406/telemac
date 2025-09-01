!> @brief COMPUTES THE FOLLOWING VECTOR IN FINITE ELEMENTS:
!!
!! @verbatim
!!                    /
!!    VEC(I) = XMUL  /    PSI(I)  D(OMEGA)
!!                  /OMEGA
!!    PSI(I) IS A BASE OF TYPE QUASI-BUBBLE TRIANGLE
!! @endverbatim
!!
!! @warning THE JACOBIAN MUST BE POSITIVE
!!
!! @warning THE RESULT IS IN W IN NOT ASSEMBLED FORM
!!
!! @param[in]     XMUL   MULTIPLICATION COEFFICIENT
!! @param[in]     SURFAC AREA OF TRIANGLES
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
!! @param[in,out] W1     RESULT IN NON ASSEMBLED FORM
!! @param[in,out] W2     RESULT IN NON ASSEMBLED FORM
!! @param[in,out] W3     RESULT IN NON ASSEMBLED FORM
!! @param[in,out] W4     RESULT IN NON ASSEMBLED FORM
      SUBROUTINE VC00BB
     &(XMUL,SURFAC,NELEM,NELMAX,W1,W2,W3,W4)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NELEM,NELMAX
!
      DOUBLE PRECISION, INTENT(INOUT) :: W1(NELMAX),W2(NELMAX)
      DOUBLE PRECISION, INTENT(INOUT) :: W3(NELMAX),W4(NELMAX)
      DOUBLE PRECISION, INTENT(IN)    :: SURFAC(NELMAX)
      DOUBLE PRECISION, INTENT(IN)    :: XMUL
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM
      DOUBLE PRECISION X2SUR9,COEF
!
!-----------------------------------------------------------------------
!
      X2SUR9 = 2 * XMUL / 9.D0
!
!-----------------------------------------------------------------------
!
      DO IELEM = 1 , NELEM
!
      COEF = X2SUR9 * SURFAC(IELEM)
!
      W1(IELEM) = COEF
      W2(IELEM) = COEF
      W3(IELEM) = COEF
      W4(IELEM) = COEF*1.5D0
!
      ENDDO ! IELEM
!
!-----------------------------------------------------------------------
!
      RETURN
      END
