!> @brief COMPUTES THE COEFFICIENTS OF THE FOLLOWING MATRIX:
!!
!! @verbatim
!!  EXAMPLE WITH ICOORD=1
!!                   /           D
!!  A(I,J)= -XMUL   /  PSI2(J) * --( F * PSI1(I) ) D(OMEGA)
!!                 /OMEGA        DX
!!  BEWARE THE MINUS SIGN !!
!!  PSI1: BASES OF TYPE QUASI-BUBBLE TRIANGLE
!!  PSI2: BASES OF TYPE P1 TRIANGLE
!!  IT WOULD BE A DERIVATIVE WRT Y WITH ICOORD=2
!! @endverbatim
!!
!! @warning THE JACOBIAN MUST BE POSITIVE
!!
!! @param[in,out] A11    ELEMENT (1,1) OF THE MATRIX
!! @param[in,out] A12    ELEMENT (1,2) OF THE MATRIX
!! @param[in,out] A13    ELEMENT (1,3) OF THE MATRIX
!! @param[in,out] A21    ELEMENT (2,1) OF THE MATRIX
!! @param[in,out] A22    ELEMENT (2,2) OF THE MATRIX
!! @param[in,out] A23    ELEMENT (2,3) OF THE MATRIX
!! @param[in,out] A31    ELEMENT (3,1) OF THE MATRIX
!! @param[in,out] A32    ELEMENT (3,2) OF THE MATRIX
!! @param[in,out] A33    ELEMENT (3,3) OF THE MATRIX
!! @param[in,out] A41    ELEMENT (4,1) OF THE MATRIX
!! @param[in,out] A42    ELEMENT (4,2) OF THE MATRIX
!! @param[in,out] A43    ELEMENT (4,3) OF THE MATRIX
!! @param[in]     XMUL   MULTIPLICATION FACTOR
!! @param[in]     SF     STRUCTURE OF FUNCTIONS F
!! @param[in]     F      FUNCTION USED IN THE FORMULA
!! @param[in]     XEL    ABSCISSAE OF POINTS IN THE MESH, PER ELEMENT
!! @param[in]     YEL    ORDINATES OF POINTS IN THE MESH, PER ELEMENT
!! @param[in]     IKLE1  FIRST POINTS OF TRIANGLES
!! @param[in]     IKLE2  SECOND POINTS OF TRIANGLES
!! @param[in]     IKLE3  THIRD POINTS OF TRIANGLES
!! @param[in]     IKLE4  FOURTH POINTS OF TRIANGLES (QUADRATIC)
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
!! @param[in]     ICOORD 1: DERIVATIVE ALONG X, 2: ALONG Y
      SUBROUTINE MT11BA
     &(  A11 , A12 , A13 ,
     &   A21 , A22 , A23 ,
     &   A31 , A32 , A33 ,
     &   A41 , A42 , A43 ,
     &   XMUL,SF,F,XEL,YEL,IKLE1,IKLE2,IKLE3,IKLE4,
     &   NELEM,NELMAX,ICOORD)
!
      USE BIEF, EX_MT11BA => MT11BA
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
      DOUBLE PRECISION, INTENT(INOUT) :: A11(*),A12(*),A13(*)
      DOUBLE PRECISION, INTENT(INOUT) :: A21(*),A22(*),A23(*)
      DOUBLE PRECISION, INTENT(INOUT) :: A31(*),A32(*),A33(*)
      DOUBLE PRECISION, INTENT(INOUT) :: A41(*),A42(*),A43(*)
!
      DOUBLE PRECISION, INTENT(IN) :: XMUL
      DOUBLE PRECISION, INTENT(IN) :: F(*)
!
!     STRUCTURE OF F
      TYPE(BIEF_OBJ), INTENT(IN) :: SF
!
      DOUBLE PRECISION, INTENT(IN) :: XEL(NELMAX,3),YEL(NELMAX,3)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM,IELMF
      DOUBLE PRECISION X2,X3,Y2,Y3,F1,F2,F3,F4,XSUR72,XSUR36,XSUR18
      DOUBLE PRECISION XSU216
!
!-----------------------------------------------------------------------
!
      IELMF=SF%ELM
!
      XSU216 = XMUL /216.D0
      XSUR72 = XMUL / 72.D0
      XSUR36 = XMUL / 36.D0
      XSUR18 = XMUL / 18.D0
!
!-----------------------------------------------------------------------
!  CASE WHERE F IS OF TYPE P1
!-----------------------------------------------------------------------
!
      IF(IELMF.EQ.11) THEN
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
        F1  =  F(IKLE1(IELEM))
        F2  =  F(IKLE2(IELEM))
        F3  =  F(IKLE3(IELEM))
!
!   EXTRADIAGONAL TERMS
!
        A12(IELEM)=(5*Y3*F3+5*Y3*F2+14*Y3*F1-18*Y2*F2-18*Y2*F1)*XSU216
        A13(IELEM)=(18*Y3*F3+18*Y3*F1-5*Y2*F3-5*Y2*F2-14*Y2*F1)*XSU216
        A21(IELEM)=-(5*Y3*F3+14*Y3*F2+5*Y3*F1-5*Y2*F3+4*Y2*
     &                                               F2+13*Y2*F1)*XSU216
        A23(IELEM)=-(18*Y3*F3+18*Y3*F2-13*Y2*F3-4*Y2*F2+5*Y2*F1)*XSU216
        A31(IELEM)=(4*Y3*F3-5*Y3*F2+13*Y3*F1+14*Y2*F3+5*Y2*
     &                                               F2+5*Y2*F1)*XSU216
        A32(IELEM)=-(4*Y3*F3+13*Y3*F2-5*Y3*F1-18*Y2*F3-18*Y2*F2)*XSU216
        A41(IELEM)=-(Y3-Y2)*(F3+F2+F1)*XSUR18
        A42(IELEM)=Y3*(F3+F2+F1)*XSUR18
        A43(IELEM)=-Y2*(F3+F2+F1)*XSUR18
!
!   DIAGONAL TERMS
!
        A11(IELEM)=(13*Y3*F3-5*Y3*F2+40*Y3*F1+5*Y2*F3-13*Y2*
     &                                               F2-40*Y2*F1)*XSU216
        A22(IELEM)=-(13*Y3*F3+40*Y3*F2-5*Y3*F1-18*Y2*F3+18*Y2*F1)*XSU216
        A33(IELEM)=-(18*Y3*F2-18*Y3*F1-40*Y2*F3-13*Y2*F2+5*Y2*F1)*XSU216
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
        F1  =  F(IKLE1(IELEM))
        F2  =  F(IKLE2(IELEM))
        F3  =  F(IKLE3(IELEM))
!
!   EXTRADIAGONAL TERMS
!
        A12(IELEM)=(18*X2*F2+18*X2*F1-5*X3*F3-5*X3*F2-14*X3*F1)*XSU216
        A13(IELEM)=(5*X2*F3+5*X2*F2+14*X2*F1-18*X3*F3-18*X3*F1)*XSU216
        A21(IELEM)=-(5*X2*F3-4*X2*F2-13*X2*F1-5*X3*F3-14*X3*
     &   F2-5*X3*F1)*XSU216
        A23(IELEM)=-(13*X2*F3+4*X2*F2-5*X2*F1-18*X3*F3-18*X3*F2)*XSU216
        A31(IELEM)=-(14*X2*F3+5*X2*F2+5*X2*F1+4*X3*F3-5*X3*
     &   F2+13*X3*F1)*XSU216
        A32(IELEM)=-(18*X2*F3+18*X2*F2-4*X3*F3-13*X3*F2+5*X3*F1)*XSU216
        A41(IELEM)=-(X2-X3)*(F3+F2+F1)*XSUR18
        A42(IELEM)=-X3*(F3+F2+F1)*XSUR18
        A43(IELEM)=X2*(F3+F2+F1)*XSUR18
!
!   DIAGONAL TERMS
!
        A11(IELEM)=-(5*X2*F3-13*X2*F2-40*X2*F1+13*X3*F3-5*X3
     &                *F2+40*X3*F1)*XSU216
        A22(IELEM)=-(18*X2*F3-18*X2*F1-13*X3*F3-40*X3*F2+5*X3*F1)*XSU216
        A33(IELEM)=-(40*X2*F3+13*X2*F2-5*X2*F1-18*X3*F2+18*X3*F1)*XSU216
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
!-----------------------------------------------------------------------
!  CASE WHERE F IS OF TYPE QUASI-BUBBLE
!-----------------------------------------------------------------------
!
      ELSEIF(IELMF.EQ.12) THEN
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
        F1  =  F(IKLE1(IELEM))
        F2  =  F(IKLE2(IELEM))
        F3  =  F(IKLE3(IELEM))
        F4  =  F(IKLE4(IELEM))
!
!   EXTRADIAGONAL TERMS
!
        A12(IELEM)=(Y3*F3+2*Y3*F4+Y3*F2+4*Y3*F1-6*Y2*F2-6*Y2*F1)*XSUR72
        A13(IELEM)=(6*Y3*F3+6*Y3*F1-Y2*F3-2*Y2*F4-Y2*F2-4*Y2*F1)*XSUR72
        A21(IELEM)=-(Y3*F3+2*Y3*F4+4*Y3*F2+Y3*F1-Y2*F3-2*Y2*F4
     &                                         +2*Y2*F2+5*Y2*F1)*XSUR72
        A23(IELEM)=-(6*Y3*F3+6*Y3*F2-5*Y2*F3+2*Y2*F4-2*Y2*F2
     &                                                   +Y2*F1)*XSUR72
        A31(IELEM)=(2*Y3*F3-2*Y3*F4-Y3*F2+5*Y3*F1+4*Y2*F3+2*
     &                                        Y2*F4+Y2*F2+Y2*F1)*XSUR72
        A32(IELEM)=-(2*Y3*F3-2*Y3*F4+5*Y3*F2-Y3*F1-6*Y2*F3-6
     &                                                   *Y2*F2)*XSUR72
        A41(IELEM)=-(Y3-Y2)*(F3+3*F4+F2+F1)*XSUR36
        A42(IELEM)=Y3*(F3+3*F4+F2+F1)*XSUR36
        A43(IELEM)=-Y2*(F3+3*F4+F2+F1)*XSUR36
!
!   DIAGONAL TERMS
!
        A11(IELEM)=(5*Y3*F3-2*Y3*F4-Y3*F2+14*Y3*F1+Y2*F3+2*Y2
     &                                     *F4-5*Y2*F2-14*Y2*F1)*XSUR72
        A22(IELEM)=-(5*Y3*F3-2*Y3*F4+14*Y3*F2-Y3*F1-6*Y2*F3+
     &                                                  6*Y2*F1)*XSUR72
        A33(IELEM)=-(6*Y3*F2-6*Y3*F1-14*Y2*F3+2*Y2*F4-5*Y2*
     &                                                 F2+Y2*F1)*XSUR72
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
        F1  =  F(IKLE1(IELEM))
        F2  =  F(IKLE2(IELEM))
        F3  =  F(IKLE3(IELEM))
        F4  =  F(IKLE4(IELEM))
!
!   EXTRADIAGONAL TERMS
!
        A12(IELEM)=(6*X2*F2+6*X2*F1-X3*F3-2*X3*F4-X3*F2-4*X3*F1)*XSUR72
        A13(IELEM)=(X2*F3+2*X2*F4+X2*F2+4*X2*F1-6*X3*F3-6*X3*F1)*XSUR72
        A21(IELEM)=-(X2*F3+2*X2*F4-2*X2*F2-5*X2*F1-X3*F3-2*X3
     &                                        *F4-4*X3*F2-X3*F1)*XSUR72
        A23(IELEM)=-(5*X2*F3-2*X2*F4+2*X2*F2-X2*F1-6*X3*F3-6
     &                                                   *X3*F2)*XSUR72
        A31(IELEM)=-(4*X2*F3+2*X2*F4+X2*F2+X2*F1+2*X3*F3-2*X3
     &                                        *F4-X3*F2+5*X3*F1)*XSUR72
        A32(IELEM)=-(6*X2*F3+6*X2*F2-2*X3*F3+2*X3*F4-5*X3*F2
     &                                                   +X3*F1)*XSUR72
        A41(IELEM)=-(X2-X3)*(F3+3*F4+F2+F1)*XSUR36
        A42(IELEM)=-X3*(F3+3*F4+F2+F1)*XSUR36
        A43(IELEM)=X2*(F3+3*F4+F2+F1)*XSUR36
!
!   DIAGONAL TERMS
!
        A11(IELEM)=-(X2*F3+2*X2*F4-5*X2*F2-14*X2*F1+5*X3*F3-
     &                                   2*X3*F4-X3*F2+14*X3*F1)*XSUR72
        A22(IELEM)=-(6*X2*F3-6*X2*F1-5*X3*F3+2*X3*F4-14*X3*
     &                                                 F2+X3*F1)*XSUR72
        A33(IELEM)=-(14*X2*F3-2*X2*F4+5*X2*F2-X2*F1-6*X3*F2+
     &                                                  6*X3*F1)*XSUR72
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
!-----------------------------------------------------------------------
!
      ELSE
        WRITE(LU,101) IELMF
101     FORMAT(1X,'MT11BA (BIEF) :',/,
     &         1X,'DISCRETIZATION OF F : ',1I6,' NOT AVAILABLE')
        CALL PLANTE(0)
        STOP
      ENDIF
!
201   FORMAT(1X,'MT11BA (BIEF) : IMPOSSIBLE COMPONENT ',
     &          1I6,' CHECK ICOORD')
!
!-----------------------------------------------------------------------
!
      RETURN
      END
