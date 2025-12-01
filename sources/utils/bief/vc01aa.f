!> @brief COMPUTES THE FOLLOWING VECTOR IN FINITE ELEMENTS:
!!
!! @verbatim
!!                    /
!!    VEC(I) = XMUL  /    PSI(I) * F  D(OMEGA)
!!                  /OMEGA
!!    PSI(I) IS A BASE OF TYPE P1 TRIANGLE
!!    F IS A VECTOR OF DISCRETISATION P0, P1 OR DISCONTINUOUS P1
!! @endverbatim
!!
!! @warning THE JACOBIAN MUST BE POSITIVE
!!
!! @warning THE RESULT IS IN W IN NOT ASSEMBLED FORM
!!
!! @param[in]     XMUL   MULTIPLICATION COEFFICIENT
!! @param[in]     SF     BIEF_OBJ STRUCTURE OF F
!! @param[in]     F      FUNCTION USED IN THE VECTOR FORMULA
!! @param[in]     SURFAC AREA OF TRIANGLES
!! @param[in]     IKLE1  FIRST POINT OF TRIANGLES
!! @param[in]     IKLE2  SECOND POINT OF TRIANGLES
!! @param[in]     IKLE3  THIRD POINT OF TRIANGLES
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
!! @param[in,out] W1     RESULT IN NON ASSEMBLED FORM
!! @param[in,out] W2     RESULT IN NON ASSEMBLED FORM
!! @param[in,out] W3     RESULT IN NON ASSEMBLED FORM
      SUBROUTINE VC01AA
     &( XMUL,SF,F,SURFAC,
     &  IKLE1,IKLE2,IKLE3,NELEM,NELMAX,
     &  W1,W2,W3 )
!
      USE BIEF, EX_VC01AA => VC01AA
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NELEM,NELMAX
      INTEGER, INTENT(IN) :: IKLE1(NELMAX),IKLE2(NELMAX),IKLE3(NELMAX)
!
      DOUBLE PRECISION, INTENT(INOUT) :: W1(NELMAX)
      DOUBLE PRECISION, INTENT(INOUT) :: W2(NELMAX)
      DOUBLE PRECISION, INTENT(INOUT) :: W3(NELMAX)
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
      DOUBLE PRECISION XSUR03,XSUR12,F1,F2,F3,F123,COEF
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
        F123  = F1 + F2 + F3
!
        COEF = XSUR12 * SURFAC(IELEM)
!
        W1(IELEM) = COEF * ( F123 + F1 )
        W2(IELEM) = COEF * ( F123 + F2 )
        W3(IELEM) = COEF * ( F123 + F3 )
!
      ENDDO
!
!-----------------------------------------------------------------------
!
!     F IS CONSTANT BY ELEMENT
!
      ELSEIF(IELMF.EQ.10.AND.SF%DIM2.EQ.1) THEN
!
      XSUR03 = XMUL / 3.D0
!
      DO IELEM = 1 , NELEM
!
        W1(IELEM) = XSUR03 * SURFAC(IELEM) * F(IELEM)
        W2(IELEM) = W1(IELEM)
        W3(IELEM) = W1(IELEM)
!
      ENDDO
!
!-----------------------------------------------------------------------
!
!     F IS DISCONTINUOUS P1
!
      ELSEIF(IELMF.EQ.15) THEN
!
      XSUR12 = XMUL / 12.D0
!
      DO IELEM = 1 , NELEM
!
        F1  = F(IELEM)
        F2  = F(IELEM+NELEM)
        F3  = F(IELEM+2*NELEM)
        F123  = F1 + F2 + F3
!
        COEF = XSUR12 * SURFAC(IELEM)
!
        W1(IELEM) = COEF * ( F123 + F1 )
        W2(IELEM) = COEF * ( F123 + F2 )
        W3(IELEM) = COEF * ( F123 + F3 )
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
101     FORMAT(1X,'VC01AA (BIEF) :',/,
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
