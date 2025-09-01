!> @brief COMPUTES THE COEFFICIENTS OF THE FOLLOWING MATRIX:
!!
!! @verbatim
!!                              /
!!                    A    =   /  F (P *P )*J(X,Y) DX
!!                     I J    /L      I  J
!!     BY ELEMENTARY CELL; THE ELEMENT IS THE P1 SEGMENT
!!     J(X,Y): JACOBIAN OF THE ISOPARAMETRIC TRANSFORMATION
!! @endverbatim
!!
!! @warning THE JACOBIAN MUST BE POSITIVE
!!
!! @param[in,out] A11    ELEMENT (1,1) OF THE MATRIX
!! @param[in,out] A12    ELEMENT (1,2) OF THE MATRIX
!! @param[in,out] A22    ELEMENT (2,2) OF THE MATRIX
!! @param[in]     XMUL   MULTIPLICATION FACTOR
!! @param[in]     SF     BIEF_OBJ STRUCTURE OF F
!! @param[in]     F      FUNCTION F USED IN THE FORMULA
!! @param[in]     LGSEG  LENGTH OF SEGMENTS
!! @param[in]     IKLE1  FIRST POINTS OF SEGMENTS
!! @param[in]     IKLE2  SECOND POINTS OF SEGMENTS
!! @param[in]     NBOR   GLOBAL NUMBER OF BOUNDARY POINTS
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
      SUBROUTINE MT06OO
     &(A11,A12,A22,XMUL,SF,F,LGSEG,IKLE1,IKLE2,NBOR,NELEM,NELMAX)
!
      USE BIEF, EX_MT06OO => MT06OO
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NELEM,NELMAX
      INTEGER, INTENT(IN) :: IKLE1(*),IKLE2(*),NBOR(*)
!
      DOUBLE PRECISION, INTENT(IN) :: XMUL
!
      DOUBLE PRECISION, INTENT(IN) :: F(*)
!
!     STRUCTURE OF F
      TYPE(BIEF_OBJ), INTENT(IN) :: SF
!
      DOUBLE PRECISION, INTENT(IN)    :: LGSEG(NELMAX)
      DOUBLE PRECISION, INTENT(INOUT) :: A11(NELMAX)
      DOUBLE PRECISION, INTENT(INOUT) :: A12(NELMAX)
      DOUBLE PRECISION, INTENT(INOUT) :: A22(NELMAX)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM,IELMF
      DOUBLE PRECISION SUR12,DET1,F1,F2,F12
!
!-----------------------------------------------------------------------
!
      SUR12  = XMUL/12.D0
!
!-----------------------------------------------------------------------
!
      IELMF = SF%ELM
!
!     F CONSTANT BY SEGMENT, IN A BOUNDARY ARRAY
!
      IF(IELMF.EQ.0) THEN
!
        DO IELEM = 1 , NELEM
!         TO BE OPTIMISED...
          F1 = F(IELEM)
          F2 = F(IELEM)
!
          F12 = F1 + F2
!
          DET1 = LGSEG(IELEM) * SUR12
!
          A11(IELEM) = DET1 * (F12+2*F1)
          A12(IELEM) = DET1 * F12
          A22(IELEM) = DET1 * (F12+2*F2)
!
        ENDDO
!
!     F LINEAR BY SEGMENT, IN A BOUNDARY ARRAY
!     NOTE: IKLE IS HERE A BOUNDARY IKLE
!
      ELSEIF(IELMF.EQ.1) THEN
!
        DO IELEM = 1 , NELEM
!
          F1 = F(IKLE1(IELEM))
          F2 = F(IKLE2(IELEM))
          F12 = F1 + F2
          DET1 = LGSEG(IELEM) * SUR12
          A11(IELEM) = DET1 * (F12+2*F1)
          A12(IELEM) = DET1 * F12
          A22(IELEM) = DET1 * (F12+2*F2)
!
        ENDDO
!
!     F LINEAR, IN AN ARRAY DEFINED ON THE DOMAIN
!
      ELSEIF(IELMF.EQ.11.OR.IELMF.EQ.21) THEN
!
        DO IELEM = 1 , NELEM
!
          F1 = F(NBOR(IKLE1(IELEM)))
          F2 = F(NBOR(IKLE2(IELEM)))
          F12 = F1 + F2
          DET1 = LGSEG(IELEM) * SUR12
          A11(IELEM) = DET1 * (F12+2*F1)
          A12(IELEM) = DET1 * F12
          A22(IELEM) = DET1 * (F12+2*F2)
!
        ENDDO
!
!     OTHER TYPES OF DISCRETISATION OF F
!
      ELSE
!
        WRITE(LU,101) IELMF,SF%NAME
101     FORMAT(1X,'MT0600 (BIEF) :',/,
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
