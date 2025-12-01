!> @brief COMPUTES THE COEFFICIENTS OF THE FOLLOWING MATRIX:
!!
!! @verbatim
!!  EXAMPLE WITH ICOORD=1
!!                 /           D       -> -->
!!  A(I,J)= XMUL  /  PSI2(J) * --(F) * U.GRAD(PSI1(I))  D(OMEGA)
!!               /OMEGA        DX
!!  PSI1: BASES OF TYPE P1 TRIANGLE
!!  PSI2: BASES OF TYPE IELM2
!!  IT WOULD BE A DERIVATIVE WRT Y WITH ICOORD=2
!! @endverbatim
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
!! @param[in,out] A41    ELEMENT (4,1) OF THE MATRIX
!! @param[in,out] A42    ELEMENT (4,2) OF THE MATRIX
!! @param[in,out] A43    ELEMENT (4,3) OF THE MATRIX
!! @param[in,out] A44    ELEMENT (4,4) OF THE MATRIX
!! @param[in]     XMUL   MULTIPLICATION FACTOR
!! @param[in]     SF     STRUCTURE OF FUNCTIONS F
!! @param[in]     SU     BIEF_OBJ STRUCTURE OF U
!! @param[in]     SV     BIEF_OBJ STRUCTURE OF V
!! @param[in]     F      FUNCTION USED IN THE FORMULA
!! @param[in]     U      FUNCTION U USED IN THE FORMULA
!! @param[in]     V      FUNCTION V USED IN THE FORMULA
!! @param[in]     XEL    ABSCISSAE OF POINTS IN THE MESH, PER ELEMENT
!! @param[in]     YEL    ORDINATES OF POINTS IN THE MESH, PER ELEMENT
!! @param[in]     IKLE1  FIRST POINTS OF TRIANGLES
!! @param[in]     IKLE2  SECOND POINTS OF TRIANGLES
!! @param[in]     IKLE3  THIRD POINTS OF TRIANGLES
!! @param[in]     IKLE4  QUASI-BUBBLE POINT
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
!! @param[in]     ICOORD 1: DERIVATIVE ALONG X, 2: ALONG Y
      SUBROUTINE MT12BB
     &(  A11 , A12 , A13 , A14 ,
     &   A21 , A22 , A23 , A24 ,
     &   A31 , A32 , A33 , A34 ,
     &   A41 , A42 , A43 , A44 ,
     &   XMUL,SF,SU,SV,F,U,V,
     &   XEL,YEL,
     &   IKLE1,IKLE2,IKLE3,IKLE4,
     &   NELEM,NELMAX,ICOORD)
!
      USE BIEF, EX_MT12BB => MT12BB
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NELEM,NELMAX,ICOORD
      INTEGER, INTENT(IN) :: IKLE1(NELMAX),IKLE2(NELMAX)
      INTEGER, INTENT(IN) :: IKLE3(NELMAX),IKLE4(NELMAX)
!
      DOUBLE PRECISION, INTENT(INOUT) :: A11(*),A12(*),A13(*),A14(*)
      DOUBLE PRECISION, INTENT(INOUT) :: A21(*),A22(*),A23(*),A24(*)
      DOUBLE PRECISION, INTENT(INOUT) :: A31(*),A32(*),A33(*),A34(*)
      DOUBLE PRECISION, INTENT(INOUT) :: A41(*),A42(*),A43(*),A44(*)
!
      DOUBLE PRECISION, INTENT(IN) :: XMUL
      DOUBLE PRECISION, INTENT(IN) :: F(*),U(*),V(*)
!
!     STRUCTURES OF F, U, V
      TYPE(BIEF_OBJ), INTENT(IN) :: SF,SU,SV
!
      DOUBLE PRECISION, INTENT(IN) :: XEL(NELMAX,3),YEL(NELMAX,3)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM,IELMF,IELMU,IELMV
      DOUBLE PRECISION X2,X3,Y2,Y3,F1,F2,F3,F4
      DOUBLE PRECISION U1,U2,U3,U4,V1,V2,V3,V4,UX,UY
!
!-----------------------------------------------------------------------
!
      IELMF=SF%ELM
      IELMU=SU%ELM
      IELMV=SV%ELM
!
!-----------------------------------------------------------------------
!  CASE WHERE F IS OF TYPE P1
!-----------------------------------------------------------------------
!
      IF(IELMF.EQ.11) THEN
!
      IF(IELMU.EQ.10.AND.IELMV.EQ.10) THEN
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
        X2 = XEL(IELEM,2)
        X3 = XEL(IELEM,3)
        Y2 = YEL(IELEM,2)
        Y3 = YEL(IELEM,3)
!
        F1  =  F(IKLE1(IELEM))
        F2  =  F(IKLE2(IELEM)) - F1
        F3  =  F(IKLE3(IELEM)) - F1
!
        UX  =  U(IELEM)
        UY  =  V(IELEM)
!
!   EXTRADIAGONAL TERMS
!
      A12(IELEM) = ((UX*Y3-2*UX*Y2+2*UY*X2-UY*X3)*(F3*Y2-F2*Y3))
     & *XMUL/(18*(X2*Y3-X3*Y2))
!
      A13(IELEM) = ((2*UX*Y3-UX*Y2+UY*X2-2*UY*X3)*(F3*Y2-F2*Y3))
     & *XMUL/(18*(X2*Y3-X3*Y2))
!
      A14(IELEM) = ((UX*Y3-UX*Y2+UY*X2-UY*X3)*(F3*Y2-F2*Y3))
     & *XMUL/(6*(X2* Y3-X3*Y2))
!
      A21(IELEM) = (-(UX*Y3+UX*Y2-UY*X2-UY*X3)*(F3*Y2-F2*Y3))
     & *XMUL/(18*(X2*Y3-X3*Y2))
!
      A23(IELEM) = (-(2*UX*Y3-UX*Y2+UY*X2-2*UY*X3)*(F3*Y2-F2*Y3))
     & *XMUL/(18*(X2*Y3-X3*Y2))
!
      A24(IELEM) = (-(UX*Y3-UY*X3)*(F3*Y2-F2*Y3))
     & *XMUL/(6*(X2*Y3-X3*Y2))
!
      A31(IELEM) = ((UX*Y3+UX*Y2-UY*X2-UY*X3)*(F3*Y2-F2*Y3))
     & *XMUL/(18*(X2*Y3-X3*Y2))
!
      A32(IELEM) = (-(UX*Y3-2*UX*Y2+2*UY*X2-UY*X3)*(F3*Y2-F2*Y3))
     & *XMUL/(18*(X2*Y3-X3*Y2))
!
      A34(IELEM) = ((UX*Y2-UY*X2)*(F3*Y2-F2*Y3))
     & *XMUL/(6*(X2*Y3-X3*Y2))
!
      A41(IELEM) = (-(UX*Y3-UX*Y2+UY*X2-UY*X3)*(F3*Y2-F2*Y3))
     & *XMUL/(6*(X2*Y3-X3*Y2))
!
      A42(IELEM) = ((UX*Y3-UY*X3)*(F3*Y2-F2*Y3))
     & *XMUL/(6*(X2*Y3-X3*Y2))
!
      A43(IELEM) = (-(UX*Y2-UY*X2)*(F3*Y2-F2*Y3))
     & *XMUL/(6*(X2*Y3-X3*Y2))
!
!   DIAGONAL TERMS
!   THE SUM OF THE MATRIX ROWS IS 0 (VECTOR)
!
        A11(IELEM) = - A21(IELEM)  - A31(IELEM) - A41(IELEM)
        A22(IELEM) = - A12(IELEM)  - A32(IELEM) - A42(IELEM)
        A33(IELEM) = - A13(IELEM)  - A23(IELEM) - A43(IELEM)
        A44(IELEM) = - A14(IELEM)  - A24(IELEM) - A34(IELEM)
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
        Y2  =  YEL(IELEM,2)
        Y3  =  YEL(IELEM,3)
!
        F1  =  F(IKLE1(IELEM))
        F2  =  F(IKLE2(IELEM)) - F1
        F3  =  F(IKLE3(IELEM)) - F1
!
        UX  =  U(IELEM)
        UY  =  V(IELEM)
!
!   EXTRADIAGONAL TERMS
!
      A12(IELEM) = (-(UX*Y3-2*UX*Y2+2*UY*X2-UY*X3)*(X2*F3-X3*F2))
     & *XMUL/(18*(X2*Y3-X3*Y2))
!
      A13(IELEM) = (-(2*UX*Y3-UX*Y2+UY*X2-2*UY*X3)*(X2*F3-X3*F2))
     & *XMUL/(18*(X2*Y3-X3*Y2))
!
      A14(IELEM) = (-(UX*Y3-UX*Y2+UY*X2-UY*X3)*(X2*F3-X3*F2))
     & *XMUL/(6*(X2*Y3-X3*Y2))
!
      A21(IELEM) = ((UX*Y3+UX*Y2-UY*X2-UY*X3)*(X2*F3-X3*F2))
     & *XMUL/(18*(X2*Y3-X3*Y2))
!
      A23(IELEM) = ((2*UX*Y3-UX*Y2+UY*X2-2*UY*X3)*(X2*F3-X3*F2))
     & *XMUL/(18*(X2*Y3-X3*Y2))
!
      A24(IELEM) = ((UX*Y3-UY*X3)*(X2*F3-X3*F2))
     & *XMUL/(6*(X2*Y3-X3*Y2))
!
      A31(IELEM) = (-(UX*Y3+UX*Y2-UY*X2-UY*X3)*(X2*F3-X3*F2))
     & *XMUL/(18*(X2*Y3-X3*Y2))
!
      A32(IELEM) = ((UX*Y3-2*UX*Y2+2*UY*X2-UY*X3)*(X2*F3-X3*F2))
     & *XMUL/(18*(X2*Y3-X3*Y2))
!
      A34(IELEM) = (-(UX*Y2-UY*X2)*(X2*F3-X3*F2))
     & *XMUL/(6*(X2*Y3-X3*Y2))
!
      A41(IELEM) = ((UX*Y3-UX*Y2+UY*X2-UY*X3)*(X2*F3-X3*F2))
     & *XMUL/(6*(X2*Y3-X3*Y2))
!
      A42(IELEM) = (-(UX*Y3-UY*X3)*(X2*F3-X3*F2))
     & *XMUL/(6*(X2*Y3-X3*Y2))
!
      A43(IELEM) = ((UX*Y2-UY*X2)*(X2*F3-X3*F2))
     & *XMUL/(6*(X2*Y3-X3*Y2))
!
!   DIAGONAL TERMS
!   THE SUM OF THE MATRIX ROWS IS 0 (VECTOR)
!
        A11(IELEM) = - A21(IELEM)  - A31(IELEM) - A41(IELEM)
        A22(IELEM) = - A12(IELEM)  - A32(IELEM) - A42(IELEM)
        A33(IELEM) = - A13(IELEM)  - A23(IELEM) - A43(IELEM)
        A44(IELEM) = - A14(IELEM)  - A24(IELEM) - A34(IELEM)
!
        ENDDO ! IELEM
!
        ELSE
!
          WRITE(LU,201) ICOORD
          CALL PLANTE(0)
          STOP
        ENDIF
!
!
      ELSEIF(IELMU.EQ.12) THEN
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
        X2 = XEL(IELEM,2)
        X3 = XEL(IELEM,3)
        Y2 = YEL(IELEM,2)
        Y3 = YEL(IELEM,3)
!
        F1  =  F(IKLE1(IELEM))
        F2  =  F(IKLE2(IELEM)) - F1
        F3  =  F(IKLE3(IELEM)) - F1
!
        U1  =  U(IKLE1(IELEM))
        U2  =  U(IKLE2(IELEM))
        U3  =  U(IKLE3(IELEM))
        U4  =  U(IKLE4(IELEM))
        V1  =  V(IKLE1(IELEM))
        V2  =  V(IKLE2(IELEM))
        V3  =  V(IKLE3(IELEM))
        V4  =  V(IKLE4(IELEM))
!
!   EXTRADIAGONAL TERMS
!
      A12(IELEM) = (-(2*X2*V4+4*X2*V2+2*X2*V1-X3*V4-2*X3*V2-X3
     & *V1+U4*Y3-2*U4*Y2+2*U2*Y3-4*U2*Y2+U1*Y3-2*U1*Y2)*(F3+
     & F2)*(Y3+Y2))*XMUL/(216*(X2*Y3-X3*Y2))
!
      A13(IELEM) = ((2*X2*V3+X2*V4+X2*V1-4*X3*V3-2*X3*V4-2*X3*
     & V1+4*U3*Y3-2*U3*Y2+2*U4*Y3-U4*Y2+2*U1*Y3-U1*Y2)*(F3*
     & Y2-F2*Y3))*XMUL/(72*(X2*Y3-X3*Y2))
!
      A14(IELEM) = (3*(X2*V3+2*X2*V4+X2*V1-2*X3*V3-4*X3*V4-2*
     & X3*V1+2*U3*Y3-U3*Y2+4*U4*Y3-2*U4*Y2+2*U1*Y3-U1*Y2)*(
     & F3*Y2-F2*Y3)-(4*X2*V4+2*X2*V2+2*X2*V1-2*X3*V4-X3*V2-
     & X3*V1+2*U4*Y3-4*U4*Y2+U2*Y3-2*U2*Y2+U1*Y3-2*U1*Y2)*(
     & F3+F2)*(Y3+Y2))*XMUL/(216*(X2*Y3-X3*Y2))
!
      A21(IELEM) = (-(X2*V4+X2*V2+2*X2*V1+X3*V4+X3*V2+2*X3*V1-U4
     & *Y3-U4*Y2-U2*Y3-U2*Y2-2*U1*Y3-2*U1*Y2)*(F3+F2)*(Y3+Y2))
     & *XMUL/(216*(X2*Y3-X3*Y2))
!
      A23(IELEM) = (-(2*X2*V3+X2*V4+X2*V2-4*X3*V3-2*X3*V4-2*X3
     & *V2+4*U3*Y3-2*U3*Y2+2*U4*Y3-U4*Y2+2*U2*Y3-U2*Y2)*(F3*
     & Y2-F2*Y3))*XMUL/(72*(X2*Y3-X3*Y2))
!
      A24(IELEM) = (-(3*(X2*V3+2*X2*V4+X2*V2-2*X3*V3-4*X3*V4-
     & 2*X3*V2+2*U3*Y3-U3*Y2+4*U4*Y3-2*U4*Y2+2*U2*Y3-U2*Y2)*
     & (F3*Y2-F2*Y3)+(2*X2*V4+X2*V2+X2*V1+2*X3*V4+X3*V2+X3*V1-
     & 2*U4*Y3-2*U4*Y2-U2*Y3-U2*Y2-U1*Y3-U1*Y2)*(F3+F2)*(Y3+Y2)
     & ))*XMUL/(216*(X2*Y3-X3*Y2))
!
      A31(IELEM) = (-(X2*V3+X2*V4+2*X2*V1+X3*V3+X3*V4+2*X3*V1-U3
     & *Y3-U3*Y2-U4*Y3-U4*Y2-2*U1*Y3-2*U1*Y2)*(F3*Y2-F2*Y3))*XMUL/(
     & 72*(X2*Y3-X3*Y2))
!
      A32(IELEM) = (-(2*X2*V3+2*X2*V4+4*X2*V2-X3*V3-X3*V4-2*X3
     & *V2+U3*Y3-2*U3*Y2+U4*Y3-2*U4*Y2+2*U2*Y3-4*U2*Y2)*(F3*
     & Y2-F2*Y3))*XMUL/(72*(X2*Y3-X3*Y2))
!
      A34(IELEM) = (-(3*X2*V3+6*X2*V4+2*X2*V2+X2*V1-X3*V2+X3*V1
     & -3*U3*Y2-6*U4*Y2+U2*Y3-2*U2*Y2-U1*Y3-U1*Y2)*(F3*Y2-F2*
     & Y3))*XMUL/(72*(X2*Y3-X3*Y2))
!
      A41(IELEM) = ((X2*V4+X2*V2+2*X2*V1-U4*Y2-U2*Y2-2*U1*Y2)*(
     & F3+F2)*(Y3+Y2)+3*(X3*V3+X3*V4+2*X3*V1-U3*Y3-U4*Y3-2*U1
     & *Y3)*(F3*Y2-F2*Y3))*XMUL/(72*(X2*Y3-X3*Y2))
!
      A42(IELEM) = (3*(X2*V3+X2*V4+2*X2*V2-X3*V3-X3*V4-2*X3*V2+
     & U3*Y3-U3*Y2+U4*Y3-U4*Y2+2*U2*Y3-2*U2*Y2)*(F3*Y2-F2*Y3)+
     & (X2*V4+2*X2*V2+X2*V1-U4*Y2-2*U2*Y2-U1*Y2)*(F3+F2)*(Y3+
     & Y2))*XMUL/(72*(X2*Y3-X3*Y2))
!
      A43(IELEM) = ((2*X2*V3+X2*V4+X2*V2-X3*V2+X3*V1-2*U3*Y2-U4*
     & Y2+U2*Y3-U2*Y2-U1*Y3)*(F3*Y2-F2*Y3))*XMUL/(24*(X2*Y3-X3*Y2))
!
!   DIAGONAL TERMS
!   THE SUM OF EACH COLUMN IS 0
!
        A11(IELEM) = - A21(IELEM)  - A31(IELEM) - A41(IELEM)
        A22(IELEM) = - A12(IELEM)  - A32(IELEM) - A42(IELEM)
        A33(IELEM) = - A13(IELEM)  - A23(IELEM) - A43(IELEM)
        A44(IELEM) = - A14(IELEM)  - A24(IELEM) - A34(IELEM)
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
        Y2  =  YEL(IELEM,2)
        Y3  =  YEL(IELEM,3)
!
        F1  =  F(IKLE1(IELEM))
        F2  =  F(IKLE2(IELEM)) - F1
        F3  =  F(IKLE3(IELEM)) - F1
!
        U1  =  U(IKLE1(IELEM))
        U2  =  U(IKLE2(IELEM))
        U3  =  U(IKLE3(IELEM))
        U4  =  U(IKLE4(IELEM))
        V1  =  V(IKLE1(IELEM))
        V2  =  V(IKLE2(IELEM))
        V3  =  V(IKLE3(IELEM))
        V4  =  V(IKLE4(IELEM))
!
!   EXTRADIAGONAL TERMS
!
      A12(IELEM) = (2*X2*V4+4*X2*V2+2*X2*V1-X3*V4-2*X3*V2-X3*
     & V1+U4*Y3-2*U4*Y2+2*U2*Y3-4*U2*Y2+U1*Y3-2*U1*Y2)*(X2+
     & X3)*(F3+F2)*XMUL/(216*(X2*Y3-X3*Y2))
!
      A13(IELEM) = -(2*X2*V3+X2*V4+X2*V1-4*X3*V3-2*X3*V4-2*X3
     & *V1+4*U3*Y3-2*U3*Y2+2*U4*Y3-U4*Y2+2*U1*Y3-U1*Y2)*(X2*
     & F3-X3*F2)*XMUL/(72*(X2*Y3-X3*Y2))
!
      A14(IELEM) = -(3*(X2*V3+2*X2*V4+X2*V1-2*X3*V3-4*X3*V4-
     & 2*X3*V1+2*U3*Y3-U3*Y2+4*U4*Y3-2*U4*Y2+2*U1*Y3-U1*Y2)*
     & (X2*F3-X3*F2)-(4*X2*V4+2*X2*V2+2*X2*V1-2*X3*V4-X3*V2-
     & X3*V1+2*U4*Y3-4*U4*Y2+U2*Y3-2*U2*Y2+U1*Y3-2*U1*Y2)*(
     & X2+X3)*(F3+F2))*XMUL/(216*(X2*Y3-X3*Y2))
!
      A21(IELEM) = (X2*V4+X2*V2+2*X2*V1+X3*V4+X3*V2+2*X3*V1-U4*
     & Y3-U4*Y2-U2*Y3-U2*Y2-2*U1*Y3-2*U1*Y2)*(X2+X3)*(F3+F2)*XMUL/
     & (216*(X2*Y3-X3*Y2))
!
      A23(IELEM) = (2*X2*V3+X2*V4+X2*V2-4*X3*V3-2*X3*V4-2*X3*
     & V2+4*U3*Y3-2*U3*Y2+2*U4*Y3-U4*Y2+2*U2*Y3-U2*Y2)*(X2*
     & F3-X3*F2)*XMUL/(72*(X2*Y3-X3*Y2))
!
      A24(IELEM) = (3*(X2*V3+2*X2*V4+X2*V2-2*X3*V3-4*X3*V4-2*
     & X3*V2+2*U3*Y3-U3*Y2+4*U4*Y3-2*U4*Y2+2*U2*Y3-U2*Y2)*(
     & X2*F3-X3*F2)+(2*X2*V4+X2*V2+X2*V1+2*X3*V4+X3*V2+X3*V1-
     & 2*U4*Y3-2*U4*Y2-U2*Y3-U2*Y2-U1*Y3-U1*Y2)*(X2+X3)*(F3+F2)
     & )*XMUL/(216*(X2*Y3-X3*Y2))
!
      A31(IELEM) = (X2*V3+X2*V4+2*X2*V1+X3*V3+X3*V4+2*X3*V1-U3*
     & Y3-U3*Y2-U4*Y3-U4*Y2-2*U1*Y3-2*U1*Y2)*(X2*F3-X3*F2)*XMUL/(
     & 72*(X2*Y3-X3*Y2))
!
      A32(IELEM) = (2*X2*V3+2*X2*V4+4*X2*V2-X3*V3-X3*V4-2*X3*
     & V2+U3*Y3-2*U3*Y2+U4*Y3-2*U4*Y2+2*U2*Y3-4*U2*Y2)*(X2*
     & F3-X3*F2)*XMUL/(72*(X2*Y3-X3*Y2))
!
      A34(IELEM) = (3*X2*V3+6*X2*V4+2*X2*V2+X2*V1-X3*V2+X3*V1-
     & 3*U3*Y2-6*U4*Y2+U2*Y3-2*U2*Y2-U1*Y3-U1*Y2)*(X2*F3-X3*F2
     & )*XMUL/(72*(X2*Y3-X3*Y2))
!
      A41(IELEM) = -((X2*V4+X2*V2+2*X2*V1-U4*Y2-U2*Y2-2*U1*Y2)*
     & (X2+X3)*(F3+F2)+3*(X2*F3-X3*F2)*(X3*V3+X3*V4+2*X3*V1-U3
     & *Y3-U4*Y3-2*U1*Y3))*XMUL/(72*(X2*Y3-X3*Y2))
!
      A42(IELEM) = -(3*(X2*V3+X2*V4+2*X2*V2-X3*V3-X3*V4-2*X3*
     & V2+U3*Y3-U3*Y2+U4*Y3-U4*Y2+2*U2*Y3-2*U2*Y2)*(X2*F3-X3*
     & F2)+(X2*V4+2*X2*V2+X2*V1-U4*Y2-2*U2*Y2-U1*Y2)*(X2+X3)*(
     & F3+F2))*XMUL/(72*(X2*Y3-X3*Y2))
!
      A43(IELEM) = -(2*X2*V3+X2*V4+X2*V2-X3*V2+X3*V1-2*U3*Y2-U4
     & *Y2+U2*Y3-U2*Y2-U1*Y3)*(X2*F3-X3*F2)*XMUL/(24*(X2*Y3-X3*Y2))
!
!   DIAGONAL TERMS
!   THE SUM OF EACH COLUMN IS 0
!
        A11(IELEM) = - A21(IELEM)  - A31(IELEM) - A41(IELEM)
        A22(IELEM) = - A12(IELEM)  - A32(IELEM) - A42(IELEM)
        A33(IELEM) = - A13(IELEM)  - A23(IELEM) - A43(IELEM)
        A44(IELEM) = - A14(IELEM)  - A24(IELEM) - A34(IELEM)
!
        ENDDO ! IELEM
!
        ELSE
!
          WRITE(LU,201) ICOORD
          CALL PLANTE(0)
          STOP
        ENDIF
!
      ELSE
!
        WRITE(LU,301) IELMU
        CALL PLANTE(0)
        STOP
!
      ENDIF
!
!-----------------------------------------------------------------------
!  CASE WHERE F IS OF TYPE QUASI-BUBBLE
!-----------------------------------------------------------------------
!
      ELSEIF(IELMF.EQ.12) THEN
!
      IF (IELMU.EQ.10) THEN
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
        X2 = XEL(IELEM,2)
        X3 = XEL(IELEM,3)
        Y2 = YEL(IELEM,2)
        Y3 = YEL(IELEM,3)
!
        F1  =  F(IKLE1(IELEM))
        F2  =  F(IKLE2(IELEM)) - F1
        F3  =  F(IKLE3(IELEM)) - F1
        F4  =  F(IKLE4(IELEM)) - F1
!
        UX  =  U(IELEM)
        UY  =  V(IELEM)
!
!   EXTRADIAGONAL TERMS
!
      A12(IELEM) = ((UX*Y3-2*UX*Y2+2*UY*X2-UY*X3)*(3*F4*Y2-F2*Y3-F2
     & *Y2))*XMUL/(18*(X2*Y3-X3*Y2))
!
      A13(IELEM) = ((2*UX*Y3-UX*Y2+UY*X2-2*UY*X3)*(F3*Y3+F3*Y2-3*F4
     & *Y3))*XMUL/(18*(X2*Y3-X3*Y2))
!
      A14(IELEM) = ((2*UX*Y3-UX*Y2+UY*X2-2*UY*X3)*(F3*Y3+F3*Y2-3*F4
     & *Y3)+(UX*Y3-2*UX*Y2+2*UY*X2-UY*X3)*(3*F4*Y2-F2*Y3-F2*Y2))*XMUL/
     & (18*(X2*Y3-X3*Y2))
!
      A21(IELEM) = (-(UX*Y3+UX*Y2-UY*X2-UY*X3)*(3*F4*Y2-F2*Y3-F2*Y2))
     & *XMUL/(18*(X2*Y3-X3*Y2))
!
      A23(IELEM) = ((2*UX*Y3-UX*Y2+UY*X2-2*UY*X3)*(F3*Y3-2*F3*Y2-3
     & *F4*Y3+3*F4*Y2+2*F2*Y3-F2*Y2))*XMUL/(18*(X2*Y3-X3*Y2))
!
      A24(IELEM) = ((2*UX*Y3-UX*Y2+UY*X2-2*UY*X3)*(F3*Y3-2*F3*Y2-3
     & *F4*Y3+3*F4*Y2+2*F2*Y3-F2*Y2)-(UX*Y3+UX*Y2-UY*X2-UY*X3)*(3
     & *F4*Y2-F2*Y3-F2*Y2))*XMUL/(18*(X2*Y3-X3*Y2))
!
      A31(IELEM) = ((UX*Y3+UX*Y2-UY*X2-UY*X3)*(F3*Y3+F3*Y2-3*F4*Y3))
     & *XMUL/(18*(X2*Y3-X3*Y2))
!
      A32(IELEM) = ((UX*Y3-2*UX*Y2+2*UY*X2-UY*X3)*(F3*Y3-2*F3*Y2-3
     & *F4*Y3+3*F4*Y2+2*F2*Y3-F2*Y2))*XMUL/(18*(X2*Y3-X3*Y2))
!
      A34(IELEM) = ((UX*Y3+UX*Y2-UY*X2-UY*X3)*(F3*Y3+F3*Y2-3*F4*Y3)+(
     & UX*Y3-2*UX*Y2+2*UY*X2-UY*X3)*(F3*Y3-2*F3*Y2-3*F4*Y3+3*F4
     & *Y2+2*F2*Y3-F2*Y2))*XMUL/(18*(X2*Y3-X3*Y2))
!
      A41(IELEM) = (-((UX*Y3-UY*X3)*(F3*Y3+F3*Y2-3*F4*Y3)-(UX*Y2-UY*
     & X2)*(3*F4*Y2-F2*Y3-F2*Y2)))*XMUL/(6*(X2*Y3-X3*Y2))
!
      A42(IELEM) = (-((UX*Y3-UX*Y2+UY*X2-UY*X3)*(F3*Y3-2*F3*Y2-3*F4*
     & Y3+3*F4*Y2+2*F2*Y3-F2*Y2)-(UX*Y2-UY*X2)*(3*F4*Y2-F2*Y3-
     & F2*Y2)))*XMUL/(6*(X2*Y3-X3*Y2))
!
      A43(IELEM) = (-((UX*Y3-UX*Y2+UY*X2-UY*X3)*(F3*Y3-2*F3*Y2-3*F4*
     & Y3+3*F4*Y2+2*F2*Y3-F2*Y2)+(UX*Y3-UY*X3)*(F3*Y3+F3*Y2-3*
     & F4*Y3)))*XMUL/(6*(X2*Y3-X3*Y2))
!
!
!   DIAGONAL TERMS
!   THE SUM OF THE MATRIX ROWS IS 0 (VECTOR)
!
        A11(IELEM) = - A21(IELEM)  - A31(IELEM) - A41(IELEM)
        A22(IELEM) = - A12(IELEM)  - A32(IELEM) - A42(IELEM)
        A33(IELEM) = - A13(IELEM)  - A23(IELEM) - A43(IELEM)
        A44(IELEM) = - A14(IELEM)  - A24(IELEM) - A34(IELEM)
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
        Y2  =  YEL(IELEM,2)
        Y3  =  YEL(IELEM,3)
!
        F1  =  F(IKLE1(IELEM))
        F2  =  F(IKLE2(IELEM)) - F1
        F3  =  F(IKLE3(IELEM)) - F1
        F4  =  F(IKLE4(IELEM)) - F1
!
        UX  =  U(IELEM)
        UY  =  V(IELEM)
!
!   EXTRADIAGONAL TERMS
!
      A12(IELEM) = (-(UX*Y3-2*UX*Y2+2*UY*X2-UY*X3)*(3*X2*F4-X2*F2-
     & X3*F2))*XMUL/(18*(X2*Y3-X3*Y2))
!
      A13(IELEM) = (-(2*UX*Y3-UX*Y2+UY*X2-2*UY*X3)*(X2*F3+X3*F3-3*
     & X3*F4))*XMUL/(18*(X2*Y3-X3*Y2))
!
      A14(IELEM) = (-((2*UX*Y3-UX*Y2+UY*X2-2*UY*X3)*(X2*F3+X3*F3-3*
     & X3*F4)+(UX*Y3-2*UX*Y2+2*UY*X2-UY*X3)*(3*X2*F4-X2*F2-X3*F2)
     & ))*XMUL/(18*(X2*Y3-X3*Y2))
!
      A21(IELEM) = ((UX*Y3+UX*Y2-UY*X2-UY*X3)*(3*X2*F4-X2*F2-X3*F2))
     & *XMUL/(18*(X2*Y3-X3*Y2))
!
      A23(IELEM) = ((2*UX*Y3-UX*Y2+UY*X2-2*UY*X3)*(2*X2*F3-3*X2*F4
     & +X2*F2-X3*F3+3*X3*F4-2*X3*F2))*XMUL/(18*(X2*Y3-X3*Y2))
!
      A24(IELEM) = ((2*UX*Y3-UX*Y2+UY*X2-2*UY*X3)*(2*X2*F3-3*X2*F4
     & +X2*F2-X3*F3+3*X3*F4-2*X3*F2)+(UX*Y3+UX*Y2-UY*X2-UY*X3)*(3
     & *X2*F4-X2*F2-X3*F2))*XMUL/(18*(X2*Y3-X3*Y2))
!
      A31(IELEM) = (-(UX*Y3+UX*Y2-UY*X2-UY*X3)*(X2*F3+X3*F3-3*X3*F4))
     & *XMUL/(18*(X2*Y3-X3*Y2))
!
      A32(IELEM) = ((UX*Y3-2*UX*Y2+2*UY*X2-UY*X3)*(2*X2*F3-3*X2*F4
     & +X2*F2-X3*F3+3*X3*F4-2*X3*F2))*XMUL/(18*(X2*Y3-X3*Y2))
!
      A34(IELEM) = (-((UX*Y3+UX*Y2-UY*X2-UY*X3)*(X2*F3+X3*F3-3*X3*F4)
     & -(UX*Y3-2*UX*Y2+2*UY*X2-UY*X3)*(2*X2*F3-3*X2*F4+X2*F2-X3*
     & F3+3*X3*F4-2*X3*F2)))*XMUL/(18*(X2*Y3-X3*Y2))
!
      A41(IELEM) = ((UX*Y3-UY*X3)*(X2*F3+X3*F3-3*X3*F4)-(UX*Y2-UY*X2)
     & *(3*X2*F4-X2*F2-X3*F2))*XMUL/(6*(X2*Y3-X3*Y2))
!
      A42(IELEM) = (-((UX*Y3-UX*Y2+UY*X2-UY*X3)*(2*X2*F3-3*X2*F4+X2*
     & F2-X3*F3+3*X3*F4-2*X3*F2)+(UX*Y2-UY*X2)*(3*X2*F4-X2*F2-
     & X3*F2)))*XMUL/(6*(X2*Y3-X3*Y2))
!
      A43(IELEM) = (-((UX*Y3-UX*Y2+UY*X2-UY*X3)*(2*X2*F3-3*X2*F4+X2*
     & F2-X3*F3+3*X3*F4-2*X3*F2)-(UX*Y3-UY*X3)*(X2*F3+X3*F3-3*
     & X3*F4)))*XMUL/(6*(X2*Y3-X3*Y2))
!
!
!   DIAGONAL TERMS
!   THE SUM OF THE MATRIX ROWS IS 0 (VECTOR)
!
        A11(IELEM) = - A21(IELEM)  - A31(IELEM) - A41(IELEM)
        A22(IELEM) = - A12(IELEM)  - A32(IELEM) - A42(IELEM)
        A33(IELEM) = - A13(IELEM)  - A23(IELEM) - A43(IELEM)
        A44(IELEM) = - A14(IELEM)  - A24(IELEM) - A34(IELEM)
!
        ENDDO ! IELEM
!
        ELSE
!
          WRITE(LU,201) ICOORD
          CALL PLANTE(0)
          STOP
!
        ENDIF
!
!
      ELSEIF(IELMU.EQ.12) THEN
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
        X2 = XEL(IELEM,2)
        X3 = XEL(IELEM,3)
        Y2 = YEL(IELEM,2)
        Y3 = YEL(IELEM,3)
!
        F1  =  F(IKLE1(IELEM))
        F2  =  F(IKLE2(IELEM)) - F1
        F3  =  F(IKLE3(IELEM)) - F1
        F4  =  F(IKLE4(IELEM)) - F1
!
        U1  =  U(IKLE1(IELEM))
        U2  =  U(IKLE2(IELEM))
        U3  =  U(IKLE3(IELEM))
        U4  =  U(IKLE4(IELEM))
        V1  =  V(IKLE1(IELEM))
        V2  =  V(IKLE2(IELEM))
        V3  =  V(IKLE3(IELEM))
        V4  =  V(IKLE4(IELEM))
!
!   EXTRADIAGONAL TERMS
!
      A12(IELEM) = (-(2*X2*V4+4*X2*V2+2*X2*V1-X3*V4-2*X3*V2-X3
     & *V1+U4*Y3-2*U4*Y2+2*U2*Y3-4*U2*Y2+U1*Y3-2*U1*Y2)*(Y3+
     & Y2)*F4)*XMUL/(72*(X2*Y3-X3*Y2))
!
      A13(IELEM) = ((2*X2*V3+X2*V4+X2*V1-4*X3*V3-2*X3*V4-2*X3*
     & V1+4*U3*Y3-2*U3*Y2+2*U4*Y3-U4*Y2+2*U1*Y3-U1*Y2)*(F3*
     & Y3+F3*Y2-3*F4*Y3))*XMUL/(72*(X2*Y3-X3*Y2))
!
      A14(IELEM) = ((X2*V3+2*X2*V4+X2*V1-2*X3*V3-4*X3*V4-2*X3*
     & V1+2*U3*Y3-U3*Y2+4*U4*Y3-2*U4*Y2+2*U1*Y3-U1*Y2)*(F3*
     & Y3+F3*Y2-3*F4*Y3)-(4*X2*V4+2*X2*V2+2*X2*V1-2*X3*V4-
     & X3*V2-X3*V1+2*U4*Y3-4*U4*Y2+U2*Y3-2*U2*Y2+U1*Y3-2*U1*
     & Y2)*(Y3+Y2)*F4)*XMUL/(72*(X2*Y3-X3*Y2))
!
      A21(IELEM) = (-(X2*V4+X2*V2+2*X2*V1+X3*V4+X3*V2+2*X3*V1-U4
     & *Y3-U4*Y2-U2*Y3-U2*Y2-2*U1*Y3-2*U1*Y2)*(Y3+Y2)*F4)*XMUL/(72
     & *(X2*Y3-X3*Y2))
!
      A23(IELEM) = ((2*X2*V3+X2*V4+X2*V2-4*X3*V3-2*X3*V4-2*X3*
     & V2+4*U3*Y3-2*U3*Y2+2*U4*Y3-U4*Y2+2*U2*Y3-U2*Y2)*(F3*
     & Y3-2*F3*Y2-3*F4*Y3+3*F4*Y2+2*F2*Y3-F2*Y2))*XMUL/(72*(X2*
     & Y3-X3*Y2))
!
      A24(IELEM) = ((X2*V3+2*X2*V4+X2*V2-2*X3*V3-4*X3*V4-2*X3*
     & V2+2*U3*Y3-U3*Y2+4*U4*Y3-2*U4*Y2+2*U2*Y3-U2*Y2)*(F3*
     & Y3-2*F3*Y2-3*F4*Y3+3*F4*Y2+2*F2*Y3-F2*Y2)-(2*X2*V4+
     & X2*V2+X2*V1+2*X3*V4+X3*V2+X3*V1-2*U4*Y3-2*U4*Y2-U2*Y3-
     & U2*Y2-U1*Y3-U1*Y2)*(Y3+Y2)*F4)*XMUL/(72*(X2*Y3-X3*Y2))
!
      A31(IELEM) = (-(X2*V3+X2*V4+2*X2*V1+X3*V3+X3*V4+2*X3*V1-U3
     & *Y3-U3*Y2-U4*Y3-U4*Y2-2*U1*Y3-2*U1*Y2)*(F3*Y3+F3*Y2-3*
     & F4*Y3))*XMUL/(72*(X2*Y3-X3*Y2))
!
      A32(IELEM) = ((2*X2*V3+2*X2*V4+4*X2*V2-X3*V3-X3*V4-2*X3*
     & V2+U3*Y3-2*U3*Y2+U4*Y3-2*U4*Y2+2*U2*Y3-4*U2*Y2)*(F3*
     & Y3-2*F3*Y2-3*F4*Y3+3*F4*Y2+2*F2*Y3-F2*Y2))*XMUL/(72*(X2*
     & Y3-X3*Y2))
!
      A34(IELEM) = ((2*X2*V3+4*X2*V4+2*X2*V2-X3*V3-2*X3*V4-X3*
     & V2+U3*Y3-2*U3*Y2+2*U4*Y3-4*U4*Y2+U2*Y3-2*U2*Y2)*(F3*
     & Y3-2*F3*Y2-3*F4*Y3+3*F4*Y2+2*F2*Y3-F2*Y2)-(X2*V3+2*
     & X2*V4+X2*V1+X3*V3+2*X3*V4+X3*V1-U3*Y3-U3*Y2-2*U4*Y3-2*
     & U4*Y2-U1*Y3-U1*Y2)*(F3*Y3+F3*Y2-3*F4*Y3))*XMUL/(72*(X2*Y3-X3
     & *Y2))
!
      A41(IELEM) = ((X2*V4+X2*V2+2*X2*V1-U4*Y2-U2*Y2-2*U1*Y2)*(
     & Y3+Y2)*F4+(X3*V3+X3*V4+2*X3*V1-U3*Y3-U4*Y3-2*U1*Y3)*(F3
     & *Y3+F3*Y2-3*F4*Y3))*XMUL/(24*(X2*Y3-X3*Y2))
!
      A42(IELEM) = (-((X2*V3+X2*V4+2*X2*V2-X3*V3-X3*V4-2*X3*V2+
     & U3*Y3-U3*Y2+U4*Y3-U4*Y2+2*U2*Y3-2*U2*Y2)*(F3*Y3-2*F3*
     & Y2-3*F4*Y3+3*F4*Y2+2*F2*Y3-F2*Y2)-(X2*V4+2*X2*V2+X2*
     & V1-U4*Y2-2*U2*Y2-U1*Y2)*(Y3+Y2)*F4))*XMUL/(24*(X2*Y3-X3*Y2))
!
      A43(IELEM) = (-((2*X2*V3+X2*V4+X2*V2-2*X3*V3-X3*V4-X3*V2+
     & 2*U3*Y3-2*U3*Y2+U4*Y3-U4*Y2+U2*Y3-U2*Y2)*(F3*Y3-2*F3*Y2
     & -3*F4*Y3+3*F4*Y2+2*F2*Y3-F2*Y2)-(2*X3*V3+X3*V4+X3*V1-
     & 2*U3*Y3-U4*Y3-U1*Y3)*(F3*Y3+F3*Y2-3*F4*Y3)))*XMUL/(24*(X2*Y3
     & -X3*Y2))
!
!
!   DIAGONAL TERMS
!   THE SUM OF EACH COLUMN IS 0
!
        A11(IELEM) = - A21(IELEM)  - A31(IELEM) - A41(IELEM)
        A22(IELEM) = - A12(IELEM)  - A32(IELEM) - A42(IELEM)
        A33(IELEM) = - A13(IELEM)  - A23(IELEM) - A43(IELEM)
        A44(IELEM) = - A14(IELEM)  - A24(IELEM) - A34(IELEM)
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
        Y2  =  YEL(IELEM,2)
        Y3  =  YEL(IELEM,3)
!
        F1  =  F(IKLE1(IELEM))
        F2  =  F(IKLE2(IELEM)) - F1
        F3  =  F(IKLE3(IELEM)) - F1
        F4  =  F(IKLE4(IELEM)) - F1
!
        U1  =  U(IKLE1(IELEM))
        U2  =  U(IKLE2(IELEM))
        U3  =  U(IKLE3(IELEM))
        U4  =  U(IKLE4(IELEM))
        V1  =  V(IKLE1(IELEM))
        V2  =  V(IKLE2(IELEM))
        V3  =  V(IKLE3(IELEM))
        V4  =  V(IKLE4(IELEM))
!
!   EXTRADIAGONAL TERMS
!
      A12(IELEM) = ((2*X2*V4+4*X2*V2+2*X2*V1-X3*V4-2*X3*V2-X3*
     & V1+U4*Y3-2*U4*Y2+2*U2*Y3-4*U2*Y2+U1*Y3-2*U1*Y2)*(X2+
     & X3)*F4)*XMUL/(72*(X2*Y3-X3*Y2))
!
      A13(IELEM) = (-(X2*F3+X3*F3-3*X3*F4)*(2*X2*V3+X2*V4+X2*V1-
     & 4*X3*V3-2*X3*V4-2*X3*V1+4*U3*Y3-2*U3*Y2+2*U4*Y3-U4*
     & Y2+2*U1*Y3-U1*Y2))*XMUL/(72*(X2*Y3-X3*Y2))
!
      A14(IELEM) = (-((X2*F3+X3*F3-3*X3*F4)*(X2*V3+2*X2*V4+X2*V1
     & -2*X3*V3-4*X3*V4-2*X3*V1+2*U3*Y3-U3*Y2+4*U4*Y3-2*U4
     & *Y2+2*U1*Y3-U1*Y2)-(4*X2*V4+2*X2*V2+2*X2*V1-2*X3*V4-
     & X3*V2-X3*V1+2*U4*Y3-4*U4*Y2+U2*Y3-2*U2*Y2+U1*Y3-2*U1*
     & Y2)*(X2+X3)*F4))*XMUL/(72*(X2*Y3-X3*Y2))
!
      A21(IELEM) = ((X2*V4+X2*V2+2*X2*V1+X3*V4+X3*V2+2*X3*V1-U4*
     & Y3-U4*Y2-U2*Y3-U2*Y2-2*U1*Y3-2*U1*Y2)*(X2+X3)*F4)*XMUL/(72*
     & (X2*Y3-X3*Y2))
!
      A23(IELEM) = ((2*X2*F3-3*X2*F4+X2*F2-X3*F3+3*X3*F4-2*X3*
     & F2)*(2*X2*V3+X2*V4+X2*V2-4*X3*V3-2*X3*V4-2*X3*V2+4*
     & U3*Y3-2*U3*Y2+2*U4*Y3-U4*Y2+2*U2*Y3-U2*Y2))*XMUL/(72*(X2*
     & Y3-X3*Y2))
!
      A24(IELEM) = ((2*X2*F3-3*X2*F4+X2*F2-X3*F3+3*X3*F4-2*X3*
     & F2)*(X2*V3+2*X2*V4+X2*V2-2*X3*V3-4*X3*V4-2*X3*V2+2*
     & U3*Y3-U3*Y2+4*U4*Y3-2*U4*Y2+2*U2*Y3-U2*Y2)+(2*X2*V4+
     & X2*V2+X2*V1+2*X3*V4+X3*V2+X3*V1-2*U4*Y3-2*U4*Y2-U2*Y3-
     & U2*Y2-U1*Y3-U1*Y2)*(X2+X3)*F4)*XMUL/(72*(X2*Y3-X3*Y2))
!
      A31(IELEM) = ((X2*F3+X3*F3-3*X3*F4)*(X2*V3+X2*V4+2*X2*V1+
     & X3*V3+X3*V4+2*X3*V1-U3*Y3-U3*Y2-U4*Y3-U4*Y2-2*U1*Y3-2*
     & U1*Y2))*XMUL/(72*(X2*Y3-X3*Y2))
!
      A32(IELEM) = ((2*X2*F3-3*X2*F4+X2*F2-X3*F3+3*X3*F4-2*X3*
     & F2)*(2*X2*V3+2*X2*V4+4*X2*V2-X3*V3-X3*V4-2*X3*V2+U3*
     & Y3-2*U3*Y2+U4*Y3-2*U4*Y2+2*U2*Y3-4*U2*Y2))*XMUL/(72*(X2*
     & Y3-X3*Y2))
!
      A34(IELEM) = ((2*X2*F3-3*X2*F4+X2*F2-X3*F3+3*X3*F4-2*X3*
     & F2)*(2*X2*V3+4*X2*V4+2*X2*V2-X3*V3-2*X3*V4-X3*V2+U3*
     & Y3-2*U3*Y2+2*U4*Y3-4*U4*Y2+U2*Y3-2*U2*Y2)+(X2*F3+X3*
     & F3-3*X3*F4)*(X2*V3+2*X2*V4+X2*V1+X3*V3+2*X3*V4+X3*V1-
     & U3*Y3-U3*Y2-2*U4*Y3-2*U4*Y2-U1*Y3-U1*Y2))*XMUL/(72*(X2*Y3-
     & X3*Y2))
!
      A41(IELEM) = (-((X2*F3+X3*F3-3*X3*F4)*(X3*V3+X3*V4+2*X3*V1
     & -U3*Y3-U4*Y3-2*U1*Y3)+(X2*V4+X2*V2+2*X2*V1-U4*Y2-U2*Y2-
     & 2*U1*Y2)*(X2+X3)*F4))*XMUL/(24*(X2*Y3-X3*Y2))
!
      A42(IELEM) = (-((2*X2*F3-3*X2*F4+X2*F2-X3*F3+3*X3*F4-2*
     & X3*F2)*(X2*V3+X2*V4+2*X2*V2-X3*V3-X3*V4-2*X3*V2+U3*Y3-
     & U3*Y2+U4*Y3-U4*Y2+2*U2*Y3-2*U2*Y2)+(X2*V4+2*X2*V2+X2*
     & V1-U4*Y2-2*U2*Y2-U1*Y2)*(X2+X3)*F4))*XMUL/(24*(X2*Y3-X3*Y2))
!
      A43(IELEM) = (-((2*X2*F3-3*X2*F4+X2*F2-X3*F3+3*X3*F4-2*
     & X3*F2)*(2*X2*V3+X2*V4+X2*V2-2*X3*V3-X3*V4-X3*V2+2*U3*
     & Y3-2*U3*Y2+U4*Y3-U4*Y2+U2*Y3-U2*Y2)+(X2*F3+X3*F3-3*X3*
     & F4)*(2*X3*V3+X3*V4+X3*V1-2*U3*Y3-U4*Y3-U1*Y3)))*XMUL/(24*(
     & X2*Y3-X3*Y2))
!
!
!   DIAGONAL TERMS
!   THE SUM OF EACH COLUMN IS 0
!
        A11(IELEM) = - A21(IELEM)  - A31(IELEM) - A41(IELEM)
        A22(IELEM) = - A12(IELEM)  - A32(IELEM) - A42(IELEM)
        A33(IELEM) = - A13(IELEM)  - A23(IELEM) - A43(IELEM)
        A44(IELEM) = - A14(IELEM)  - A24(IELEM) - A34(IELEM)
!
        ENDDO ! IELEM
!
        ELSE
!
          WRITE(LU,201) ICOORD
          CALL PLANTE(0)
          STOP
        ENDIF
!
      ELSE
!
        WRITE(LU,301) IELMU
        CALL PLANTE(0)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
      ELSE
        WRITE(LU,101) IELMF
101     FORMAT(1X,'MT12BB (BIEF) :',/,
     &         1X,'DISCRETIZATION OF F : ',1I6,' NOT AVAILABLE')
        CALL PLANTE(0)
        STOP
      ENDIF
!
201   FORMAT(1X,'MT12BB (BIEF) : IMPOSSIBLE COMPONENT ',
     &          1I6,' CHECK ICOORD')
!
301    FORMAT(1X,'MT12BB (BIEF) :',/,
     &        1X,'DISCRETIZATION OF U : ',1I6,' NOT AVAILABLE')
!
!-----------------------------------------------------------------------
!
      RETURN
      END
