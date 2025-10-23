!> @brief COMPUTES THE FOLLOWING VECTOR IN FINITE ELEMENTS:
!!
!! @verbatim
!!                    /
!!    VEC(I) = XMUL  /    PSI(I)  D(OMEGA)
!!                  /OMEGA
!!    PSI(I) IS A BASE OF TYPE P1 TRIANGLE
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
      SUBROUTINE VC00AA
     &(XMUL,SURFAC,NELEM,NELMAX,W1,W2,W3)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NELEM,NELMAX
!
      DOUBLE PRECISION, INTENT(INOUT) :: W1(NELMAX)
      DOUBLE PRECISION, INTENT(INOUT) :: W2(NELMAX)
      DOUBLE PRECISION, INTENT(INOUT) :: W3(NELMAX)
      DOUBLE PRECISION, INTENT(IN)    :: SURFAC(NELMAX)
      DOUBLE PRECISION, INTENT(IN)    :: XMUL
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM
!
      DOUBLE PRECISION XSUR3,COEF
!
!-----------------------------------------------------------------------
!
      XSUR3 = XMUL / 3.D0
!
!-----------------------------------------------------------------------
!
      DO IELEM = 1 , NELEM
!
        COEF = XSUR3 * SURFAC(IELEM)
!
        W1(IELEM) = COEF
        W2(IELEM) = COEF
        W3(IELEM) = COEF
!
      ENDDO ! IELEM
!
!-----------------------------------------------------------------------
!
      RETURN
      END
