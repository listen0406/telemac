!> @brief COMPUTES THE FOLLOWING VECTOR IN FINITE ELEMENTS.
!!
!! @verbatim
!!                    /
!!    VEC(I) = XMUL  /    PSI(I) * F -  VOLU2D(I)*F(I)  D(OMEGA)
!!                  /OMEGA
!!    PSI (I) IS A BASE OF TYPE TRIANGLE P1
!!    F IS A DISCRETISATION VECTOR P0, P1 OR DISCONTINUOUS P1
!!    VOLU2D IS THE INTEGRAL OF THE BASES
!! @endverbatim
!!
!! @warning THE RESULT IS IN W IN NOT ASSEMBLED FORM
!!
!! @warning THE JACOBIAN MUST BE POSITIVE
!!
!! @param[in]     XMUL   MULTIPLICATION COEFFICIENT
!! @param[in]     SF     BIEF_OBJ STRUCTURE OF F
!! @param[in]     F      FUNCTION USED IN THE FORMULA
!! @param[in]     SURFAC AREA OF ELEMENTS
!! @param[in]     IKLE1  FIRST POINT IN TRIANGLE
!! @param[in]     IKLE2  SECOND POINT IN TRIANGLE
!! @param[in]     IKLE3  THIRD POINT IN TRIANGLE
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
!! @param[in,out] W      RESULT IN NON ASSEMBLED FORM
      SUBROUTINE SMOOTHING_FLUX
     &(XMUL,SF,F,SURFAC,IKLE1,IKLE2,IKLE3,NELEM,NELMAX,W)
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NELEM,NELMAX
      INTEGER, INTENT(IN) :: IKLE1(NELMAX),IKLE2(NELMAX),IKLE3(NELMAX)
!
      DOUBLE PRECISION, INTENT(INOUT) :: W(NELMAX,3)
      DOUBLE PRECISION, INTENT(IN)    :: SURFAC(NELMAX)
      DOUBLE PRECISION, INTENT(IN)    :: XMUL
!
!     STRUCTURE OF F AND REAL DATA
!
      TYPE(BIEF_OBJ), INTENT(IN)   :: SF
      DOUBLE PRECISION, INTENT(IN) :: F(*)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM,IELMF
      DOUBLE PRECISION XSUR12,F1,F2,F3,COEF
!
!-----------------------------------------------------------------------
!
      IELMF=SF%ELM
!
!-----------------------------------------------------------------------
!
!     F IS LINEAR
!
      IF(IELMF.EQ.11) THEN
!
      XSUR12 = XMUL / 12.D0
!
      DO IELEM = 1 , NELEM
!
        F1  = F(IKLE1(IELEM))
        F2  = F(IKLE2(IELEM))
        F3  = F(IKLE3(IELEM))
!
        COEF = XSUR12 * SURFAC(IELEM)
!
        W(IELEM,1) = W(IELEM,1) + COEF * ( F2+F3-2*F1 )
        W(IELEM,2) = W(IELEM,2) + COEF * ( F1+F3-2*F2 )
        W(IELEM,3) = W(IELEM,3) + COEF * ( F1+F2-2*F3 )
!
      ENDDO
!
!-----------------------------------------------------------------------
!
      ELSE
!
!-----------------------------------------------------------------------
!
        WRITE(LU,101) IELMF,SF%NAME
101     FORMAT(1X,'SMOOTHING_FLUX (TELEMAC-2D) :',/,
     &         1X,'DISCRETIZATION OF F NOT AVAILABLE:',1I6,
     &         1X,'REAL NAME: ',A6)
        CALL PLANTE(1)
        STOP
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
