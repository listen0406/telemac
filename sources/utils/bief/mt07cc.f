!> @brief BUILDS THE FOLLOWING MATRIX
!!        FOR P2 TRIANGLES:
!!
!! @verbatim
!!            T*M + (1-T) *DM
!!            M  IS THE MASS MATRIX P2*P2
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
!! @param[in,out] A15    ELEMENT (1,5) OF THE MATRIX
!! @param[in,out] A16    ELEMENT (1,6) OF THE MATRIX
!! @param[in,out] A22    ELEMENT (2,2) OF THE MATRIX
!! @param[in,out] A23    ELEMENT (2,3) OF THE MATRIX
!! @param[in,out] A24    ELEMENT (2,4) OF THE MATRIX
!! @param[in,out] A25    ELEMENT (2,5) OF THE MATRIX
!! @param[in,out] A26    ELEMENT (2,6) OF THE MATRIX
!! @param[in,out] A33    ELEMENT (3,3) OF THE MATRIX
!! @param[in,out] A34    ELEMENT (3,4) OF THE MATRIX
!! @param[in,out] A35    ELEMENT (3,5) OF THE MATRIX
!! @param[in,out] A36    ELEMENT (3,6) OF THE MATRIX
!! @param[in,out] A44    ELEMENT (4,4) OF THE MATRIX
!! @param[in,out] A45    ELEMENT (4,5) OF THE MATRIX
!! @param[in,out] A46    ELEMENT (4,6) OF THE MATRIX
!! @param[in,out] A55    ELEMENT (5,5) OF THE MATRIX
!! @param[in,out] A56    ELEMENT (5,6) OF THE MATRIX
!! @param[in,out] A66    ELEMENT (6,6) OF THE MATRIX
!! @param[in]     XMUL   MULTIPLICATION FACTOR
!! @param[in]     SF     STRUCTURE OF FUNCTIONS F
!! @param[in]     F      FUNCTION USED IN THE FORMULA
!! @param[in]     SURFAC AREA OF TRIANGLES
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
      SUBROUTINE MT07CC
     &( A11 , A12 , A13 , A14 , A15 , A16 ,
     &        A22 , A23 , A24 , A25 , A26 ,
     &              A33 , A34 , A35 , A36 ,
     &                    A44 , A45 , A46 ,
     &                          A55 , A56 ,
     &                                A66 ,
     &  XMUL,SF,F,SURFAC,NELEM,NELMAX)
!
      USE BIEF!, EX_MT07CC => MT07CC
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NELEM,NELMAX
!
      DOUBLE PRECISION, INTENT(INOUT) :: A11(*),A12(*),A13(*)
      DOUBLE PRECISION, INTENT(INOUT) :: A14(*),A15(*),A16(*)
      DOUBLE PRECISION, INTENT(INOUT) :: A22(*),A23(*),A24(*)
      DOUBLE PRECISION, INTENT(INOUT) :: A25(*),A26(*),A33(*)
      DOUBLE PRECISION, INTENT(INOUT) :: A34(*),A35(*),A36(*)
      DOUBLE PRECISION, INTENT(INOUT) :: A44(*),A45(*),A46(*)
      DOUBLE PRECISION, INTENT(INOUT) :: A55(*),A56(*),A66(*)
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
      DOUBLE PRECISION T,XSUR30,XSUR45,XSUR180
      INTEGER IELEM
!
!=======================================================================
!
      XSUR30 = XMUL/30.D0
      XSUR45 = XMUL/45.D0
      XSUR180 = XMUL/180.D0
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
!  FOR P2 ELEMENTS, DM(1) = DM(2) = DM(3) = 0
!               AND DM(4) = DM(5) = DM(6) = S/3
        A11(IELEM) = T*SURFAC(IELEM)*XSUR30
        A22(IELEM) = A11(IELEM)
        A33(IELEM) = A11(IELEM)
        A44(IELEM) = (15.D0-7.D0*T)*SURFAC(IELEM)*XSUR45
        A55(IELEM) = A44(IELEM)
        A66(IELEM) = A44(IELEM)
!
!  EXTRADIAGONAL TERMS
!
        A12(IELEM) = -SURFAC(IELEM)*T*XSUR180
        A13(IELEM) = A12(IELEM)
        A14(IELEM) = 0.D0
        A15(IELEM) = -SURFAC(IELEM)*T*XSUR45
        A16(IELEM) = 0.D0
        A23(IELEM) = A12(IELEM)
        A24(IELEM) = 0.D0
        A25(IELEM) = 0.D0
        A26(IELEM) = A15(IELEM)
        A34(IELEM) = A15(IELEM)
        A35(IELEM) = 0.D0
        A36(IELEM) = 0.D0
        A45(IELEM) = (15.D0-11.D0*T)*SURFAC(IELEM)*XSUR45
        A46(IELEM) = A45(IELEM)
        A56(IELEM) = A45(IELEM)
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
101     FORMAT(1X,'MT07CC (BIEF) :',/,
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
