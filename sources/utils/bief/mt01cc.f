!> @brief BUILDS THE MASS MATRIX FOR P2 TRIANGLES.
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
!! @param[in]     SURFAC AREA OF TRIANGLES
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
      SUBROUTINE MT01CC
     &( A11 , A12 , A13 , A14 , A15 , A16 ,
     &        A22 , A23 , A24 , A25 , A26 ,
     &              A33 , A34 , A35 , A36 ,
     &                    A44 , A45 , A46 ,
     &                          A55 , A56 ,
     &                                A66 ,
     &  XMUL,SURFAC,NELEM,NELMAX )
!
      USE BIEF !, EX_MT01CC => MT01CC
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NELEM,NELMAX
!
      DOUBLE PRECISION, INTENT(INOUT) :: A11(*),A12(*),A13(*),A14(*)
      DOUBLE PRECISION, INTENT(INOUT) :: A15(*),A16(*)
      DOUBLE PRECISION, INTENT(INOUT) ::        A22(*),A23(*),A24(*)
      DOUBLE PRECISION, INTENT(INOUT) :: A25(*),A26(*)
      DOUBLE PRECISION, INTENT(INOUT) :: A33(*),A34(*),A35(*),A36(*)
      DOUBLE PRECISION, INTENT(INOUT) :: A44(*),A45(*),A46(*)
      DOUBLE PRECISION, INTENT(INOUT) :: A55(*),A56(*),A66(*)
!
      DOUBLE PRECISION, INTENT(IN) :: XMUL
!
      DOUBLE PRECISION, INTENT(IN) :: SURFAC(NELMAX)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     DECLARATIONS SPECIFIC TO THIS SUBROUTINE
!
      INTEGER IELEM
      DOUBLE PRECISION XSUR180
!
!=======================================================================
!
      XSUR180 = XMUL / 180.D0
!
      DO IELEM = 1 , NELEM
!
!  EXTRADIAGONAL TERMS
!
        A12(IELEM) = - SURFAC(IELEM) * XSUR180
        A13(IELEM) =          A12(IELEM)
        A14(IELEM) =   0.D0
        A15(IELEM) =   4.D0 * A12(IELEM)
        A16(IELEM) =   0.D0
        A23(IELEM) =          A12(IELEM)
        A24(IELEM) =   0.D0
        A25(IELEM) =   0.D0
        A26(IELEM) =          A15(IELEM)
        A34(IELEM) =          A15(IELEM)
        A35(IELEM) =   0.D0
        A36(IELEM) =   0.D0
        A45(IELEM) = - 4.D0 * A15(IELEM)
        A46(IELEM) =          A45(IELEM)
        A56(IELEM) =          A45(IELEM)
!
!  DIAGONAL TERMS
!
        A11(IELEM) = - 6.D0 * A12(IELEM)
        A22(IELEM) =          A11(IELEM)
        A33(IELEM) =          A11(IELEM)
        A44(IELEM) = - 8.D0 * A15(IELEM)
        A55(IELEM) =          A44(IELEM)
        A66(IELEM) =          A44(IELEM)
!
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
