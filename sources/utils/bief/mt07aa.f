!> @brief BUILDS THE MASS MATRIX
!!        WITH LOCAL MASS-LUMPING ACCORDING TO A LOCAL
!!        COEFFICIENT TETA (P0 FUNCTION) (HERE THE FUNCTION F).
!!        THE ELEMENT IS THE P1 TRIANGLE.
!!
!! @verbatim
!!            M = TETA     * MASS MATRIX
!!              + (1-TETA) * DIAGONAL MATRIX
!!            THIS MATRIX IS SUBSEQUENTLY MULTIPLIED BY XMUL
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
!! @param[in]     SF     STRUCTURE OF FUNCTIONS F
!! @param[in]     F      FUNCTION USED IN THE FORMULA
!! @param[in]     SURFAC AREA OF TRIANGLES
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
      SUBROUTINE MT07AA
     &( A11 , A12 , A13 ,
     &        A22 , A23 ,
     &              A33 ,
     &  XMUL,SF,F,SURFAC,NELEM,NELMAX)
!
      USE BIEF, EX_MT07AA => MT07AA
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
      DOUBLE PRECISION, INTENT(IN) :: F(*)
!
!     STRUCTURE OF F
      TYPE(BIEF_OBJ), INTENT(IN) :: SF
!
      DOUBLE PRECISION, INTENT(IN) :: SURFAC(NELMAX)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     DECLARATIONS SPECIFIC TO THIS SUBROUTINE
!
      INTEGER IELMF,IELEM
!
      DOUBLE PRECISION SUR12,DET,T
!
!-----------------------------------------------------------------------
!
      SUR12 = XMUL/12.D0
!
!-----------------------------------------------------------------------
!
      IELMF = SF%ELM
!
!  CASE WHERE F IS CONSTANT BY ELEMENT
!
      IF(IELMF.EQ.10) THEN
!
      DO IELEM = 1 , NELEM
!
      DET = SURFAC(IELEM) * SUR12
      T   = F(IELEM)
!
!***********************************************************************
!
!  ELEMENTS OFF THE DIAGONAL
!
      A12(IELEM) = T * DET
      A13(IELEM) = T * DET
      A23(IELEM) = T * DET
!
!  DIAGONAL TERMS
!
      A11(IELEM) = ( DET + DET ) * (2.D0 - T)
      A22(IELEM) = ( DET + DET ) * (2.D0 - T)
      A33(IELEM) = ( DET + DET ) * (2.D0 - T)
!
!   END OF THE LOOP ON THE ELEMENTS
!
      ENDDO ! IELEM
!
!-----------------------------------------------------------------------
!
!     OTHER TYPES OF DISCRETISATION OF F
!
      ELSE
!
        WRITE(LU,101) IELMF,SF%NAME
101     FORMAT(1X,'MT07AA (BIEF) :',/,
     &         1X,'DISCRETIZATION OF F NOT AVAILABLE:',1I6,
     &         1X,'REAL NAME: ',A6)
        CALL PLANTE(0)
        STOP
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
