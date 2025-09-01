!> @brief COMPUTES THE COEFFICIENTS OF THE FOLLOWING MATRIX:
!!
!! @verbatim
!!  EXAMPLE WITH ICOORD = 1
!!                  /           D
!! A(I,J)= XMUL *  /  PSI1(I) * --( PSI2(J) ) D(OMEGA)
!!                /OMEGA        DX
!!  ICOORD=2 WOULD GIVE A DERIVATIVE WRT Y
!!  PSI1: BASES OF TYPE LINEAR TRIANGLE
!!  PSI2: BASES OF TYPE QUASI-BUBBLE TRIANGLE
!! @endverbatim
!!
!! @note THE EXPRESSION OF THIS MATRIX IS THE TRANSPOSE
!!       OF THAT IN MT13BB.
!!
!! @warning THE JACOBIAN MUST BE POSITIVE
!!
!! @param[in,out] A11    ELEMENT (1,1) OF THE MATRIX
!! @param[in,out] A12    ELEMENT (1,2) OF THE MATRIX
!! @param[in,out] A13    ELEMENT (1,3) OF THE MATRIX
!! @param[in,out] A14    ELEMENT (1,4) OF THE MATRIX
!! @param[in,out] A21    ELEMENT (2,1) OF THE MATRIX
!! @param[in,out] A22    ELEMENT (2,2) OF THE MATRIX
!! @param[in,out] A23    ELEMENT (2,3) OF THE MATRIX
!! @param[in,out] A24    ELEMENT (2,4) OF THE MATRIX
!! @param[in,out] A31    ELEMENT (3,1) OF THE MATRIX
!! @param[in,out] A32    ELEMENT (3,2) OF THE MATRIX
!! @param[in,out] A33    ELEMENT (3,3) OF THE MATRIX
!! @param[in,out] A34    ELEMENT (3,4) OF THE MATRIX
!! @param[in]     XMUL   MULTIPLICATION FACTOR
!! @param[in]     XEL    ABSCISSAE OF POINTS IN THE MESH, PER ELEMENT
!! @param[in]     YEL    ORDINATES OF POINTS IN THE MESH, PER ELEMENT
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
!! @param[in]     ICOORD 1: DERIVATIVE ALONG X, 2: ALONG Y
      SUBROUTINE MT13AB
     &(  A11 , A12 , A13 , A14 ,
     &   A21 , A22 , A23 , A24 ,
     &   A31 , A32 , A33 , A34 ,
     &   XMUL,XEL,YEL,NELEM,NELMAX,ICOORD)
!
      USE BIEF, EX_MT13AB => MT13AB
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NELEM,NELMAX,ICOORD
!
      DOUBLE PRECISION, INTENT(INOUT) :: A11(*),A12(*),A13(*),A14(*)
      DOUBLE PRECISION, INTENT(INOUT) :: A21(*),A22(*),A23(*),A24(*)
      DOUBLE PRECISION, INTENT(INOUT) :: A31(*),A32(*),A33(*),A34(*)
!
      DOUBLE PRECISION, INTENT(IN) :: XMUL
!
      DOUBLE PRECISION, INTENT(IN) :: XEL(NELMAX,3),YEL(NELMAX,3)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM
      DOUBLE PRECISION X2,X3,Y2,Y3
      DOUBLE PRECISION XSUR6,XSUR18
!
!-----------------------------------------------------------------------
!
      XSUR6  = XMUL/6.D0
      XSUR18 = XMUL/18.D0
!
!================================
!  DERIVATIVE WRT X  =
!================================
!
        IF(ICOORD.EQ.1) THEN
!
!   LOOP ON THE ELEMENTS
!
        DO IELEM = 1 , NELEM
!
!   INITIALISES THE GEOMETRICAL VARIABLES
!
        Y2 = YEL(IELEM,2)
        Y3 = YEL(IELEM,3)
!
!   EXTRADIAGONAL TERMS
!
        A12(IELEM)=(    Y2 + 2*Y3 ) * XSUR18
        A13(IELEM)=( -2*Y2 -   Y3 ) * XSUR18
        A14(IELEM)=( -  Y2 +   Y3 ) * XSUR6
        A21(IELEM)=(  3*Y2 - 2*Y3 ) * XSUR18
        A23(IELEM)=( -3*Y2 +   Y3 ) * XSUR18
        A24(IELEM)=(       -   Y3 ) * XSUR6
        A31(IELEM)=(  2*Y2 - 3*Y3 ) * XSUR18
        A32(IELEM)=( -  Y2 + 3*Y3 ) * XSUR18
        A34(IELEM)=     Y2          * XSUR6
!
!   DIAGONAL TERMS
!   THE SUM OF EACH LINE IS 0
!
        A11(IELEM) = - A12(IELEM) - A13(IELEM) - A14(IELEM)
        A22(IELEM) = - A21(IELEM) - A23(IELEM) - A24(IELEM)
        A33(IELEM) = - A31(IELEM) - A32(IELEM) - A34(IELEM)
!
      ENDDO ! IELEM
!
        ELSEIF(ICOORD.EQ.2) THEN
!
!================================
!  DERIVATIVE WRT Y  =
!================================
!
        DO IELEM = 1 , NELEM
!
!   INITIALISES THE GEOMETRICAL VARIABLES
!
        X2  =  XEL(IELEM,2)
        X3  =  XEL(IELEM,3)
!
!   EXTRADIAGONAL TERMS
!
        A12(IELEM)=( -  X2 - 2*X3 ) * XSUR18
        A13(IELEM)=(  2*X2 +   X3 ) * XSUR18
        A14(IELEM)=(    X2 -   X3 ) * XSUR6
        A21(IELEM)=( -3*X2 + 2*X3 ) * XSUR18
        A23(IELEM)=(  3*X2 -   X3 ) * XSUR18
        A24(IELEM)=            X3   * XSUR6
        A31(IELEM)=( -2*X2 + 3*X3 ) * XSUR18
        A32(IELEM)=(    X2 - 3*X3 ) * XSUR18
        A34(IELEM)=( -  X2        ) * XSUR6
!
!   DIAGONAL TERMS
!   THE SUM OF THE MATRIX ROWS IS 0
!
        A11(IELEM) = - A12(IELEM) - A13(IELEM) - A14(IELEM)
        A22(IELEM) = - A21(IELEM) - A23(IELEM) - A24(IELEM)
        A33(IELEM) = - A31(IELEM) - A32(IELEM) - A34(IELEM)
!
        ENDDO ! IELEM
!
        ELSE
!
          WRITE(LU,201) ICOORD
          CALL PLANTE(0)
!
        ENDIF
!
201       FORMAT(1X,'MT13AB (BIEF) : IMPOSSIBLE COMPONENT ',
     &              1I6,' CHECK ICOORD')
!
!-----------------------------------------------------------------------
!
      RETURN
      END
