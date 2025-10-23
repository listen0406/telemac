!> @brief BUILDS THE FOLLOWING MATRIX
!!        FOR QUASI-BUBBLE TRIANGLES:
!!
!! @verbatim
!!            T*M + (1-T) *DM
!!            M  IS THE MASS MATRIX QB*QB
!!            DM IS MASS-LUMPED M
!!            T IS A VECTOR CONSTANT BY ELEMENT
!! @endverbatim
!!
!! @warning THE JACOBIAN MUST BE POSITIVE
!!
!! @param[in,out] A11    ELEMENT (1,1) OF THE MATRIX
!! @param[in,out] A12    ELEMENT (1,2) OF THE MATRIX
!! @param[in,out] A13    ELEMENT (1,3) OF THE MATRIX
!! @param[in,out] A14    ELEMENT (1,4) OF THE MATRIX
!! @param[in,out] A22    ELEMENT (2,2) OF THE MATRIX
!! @param[in,out] A23    ELEMENT (2,3) OF THE MATRIX
!! @param[in,out] A24    ELEMENT (2,4) OF THE MATRIX
!! @param[in,out] A33    ELEMENT (3,3) OF THE MATRIX
!! @param[in,out] A34    ELEMENT (3,4) OF THE MATRIX
!! @param[in,out] A44    ELEMENT (4,4) OF THE MATRIX
!! @param[in]     XMUL   MULTIPLICATION FACTOR
!! @param[in]     SF     STRUCTURE OF FUNCTIONS F
!! @param[in]     F      FUNCTION USED IN THE FORMULA
!! @param[in]     SURFAC AREA OF TRIANGLES
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
      SUBROUTINE MT07BB
     &( A11 , A12 , A13 , A14 ,
     &        A22 , A23 , A24 ,
     &              A33 , A34 ,
     &                    A44 ,
     &  XMUL,SF,F,SURFAC,NELEM,NELMAX)
!
      USE BIEF, EX_MT07BB => MT07BB
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NELEM,NELMAX
!
      DOUBLE PRECISION, INTENT(INOUT) :: A11(*),A12(*),A13(*),A14(*)
      DOUBLE PRECISION, INTENT(INOUT) ::        A22(*),A23(*),A24(*)
      DOUBLE PRECISION, INTENT(INOUT) ::               A33(*),A34(*)
      DOUBLE PRECISION, INTENT(INOUT) ::                      A44(*)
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
      DOUBLE PRECISION T,XSUR06,XSUR09,XSUR36
      INTEGER IELEM
!
!=======================================================================
!
      XSUR06 = XMUL/6.D0
      XSUR09 = XMUL/9.D0
      XSUR36 = XMUL/36.D0
!
!-----------------------------------------------------------------------
!
      IF(SF%ELM.EQ.10) THEN
!
!-----------------------------------------------------------------------
!
!   P0 DISCRETISATION OF F:
!
      DO IELEM = 1 , NELEM
!
!   INITIALISES THE INTERMEDIATE VARIABLES
!
        T = F(IELEM)
!
!  DIAGONAL TERMS
!
        A11(IELEM) = -(T-2)*SURFAC(IELEM)*XSUR09
        A22(IELEM) = A11(IELEM)
        A33(IELEM) = A11(IELEM)
        A44(IELEM) = -(T-2)*SURFAC(IELEM)*XSUR06
!
!  EXTRADIAGONAL TERMS
!
        A12(IELEM) = SURFAC(IELEM)*T*XSUR36
        A13(IELEM) = A12(IELEM)
        A14(IELEM) = 2*A12(IELEM)
        A23(IELEM) = A12(IELEM)
        A24(IELEM) = A14(IELEM)
        A34(IELEM) = A14(IELEM)
!
      ENDDO ! IELEM
!
!-----------------------------------------------------------------------
!
!  ANOTHER DISCRETISATION OF F
!      ELSEIF(SF%ELM.EQ.XX) THEN
!
!-----------------------------------------------------------------------
!
      ELSE
!
        WRITE(LU,101) SF%ELM,SF%NAME
101     FORMAT(1X,'MT07BB (BIEF) :',/,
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
