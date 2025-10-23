!> @brief COMPUTES THE FOLLOWING VECTOR IN FINITE ELEMENTS:
!!
!! @verbatim
!!                    /
!!    VEC(I) = XMUL  /    PSI(I)  D(OMEGA)
!!                  /OMEGA
!!    PSI(I) IS A BASE OF TYPE P2 TRIANGLE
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
!! @param[in,out] W5     RESULT IN NON ASSEMBLED FORM
!! @param[in,out] W6     RESULT IN NON ASSEMBLED FORM
      SUBROUTINE VC00CC
     &(XMUL,SURFAC,NELEM,NELMAX,W1,W2,W3,W4,W5,W6)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NELEM,NELMAX
!
      DOUBLE PRECISION, INTENT(INOUT):: W1(NELMAX),W2(NELMAX),W3(NELMAX)
      DOUBLE PRECISION, INTENT(INOUT):: W4(NELMAX),W5(NELMAX),W6(NELMAX)
      DOUBLE PRECISION, INTENT(IN)   :: SURFAC(NELMAX)
      DOUBLE PRECISION, INTENT(IN)   :: XMUL
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM
      DOUBLE PRECISION XSUR3,COEF
!
!-----------------------------------------------------------------------
!
      XSUR3=XMUL/3.D0
!
      DO IELEM = 1 , NELEM
!
      COEF = XSUR3 * SURFAC(IELEM)
!
      W1(IELEM) = 0.D0
      W2(IELEM) = 0.D0
      W3(IELEM) = 0.D0
      W4(IELEM) = COEF
      W5(IELEM) = COEF
      W6(IELEM) = COEF
!
      ENDDO ! IELEM
!
!-----------------------------------------------------------------------
!
      RETURN
      END
