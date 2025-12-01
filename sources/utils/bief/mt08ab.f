!> @brief COMPUTES THE COEFFICIENTS OF THE FOLLOWING MATRIX:
!!
!! @verbatim
!!  EXAMPLE WITH ICOORD = 1
!!                   /                     D
!!  A(I,J)= -XMUL   /  PSI2(J) *    F    * --( PSI1(I) ) D(OMEGA)
!!                 /OMEGA                  DX
!!  BEWARE THE MINUS SIGN !!
!!  PSI1: BASES OF TYPE P1 TRIANGLE
!!  PSI2: BASES OF TYPE QUASI-BUBBLE TRIANGLE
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
!! @param[in]     XMUL   MULTIPLICATION FACTOR
!! @param[in]     SF     STRUCTURE OF FUNCTIONS F
!! @param[in]     F      FUNCTION USED IN THE FORMULA
!! @param[in]     XEL    ABSCISSAE OF POINTS IN THE MESH, PER ELEMENT
!! @param[in]     YEL    ORDINATES OF POINTS IN THE MESH, PER ELEMENT
!! @param[in]     IKLE1  FIRST POINTS OF TRIANGLES
!! @param[in]     IKLE2  SECOND POINTS OF TRIANGLES
!! @param[in]     IKLE3  THIRD POINTS OF TRIANGLES
!! @param[in]     IKLE4
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
!! @param[in]     ICOORD 1: DERIVATIVE ALONG X, 2: ALONG Y
      SUBROUTINE MT08AB
     &(  A11 , A12 , A13 , A14 ,
     &   A21 , A22 , A23 , A24 ,
     &   A31 , A32 , A33 , A34 ,
     &   XMUL,SF,F,XEL,YEL,IKLE1,IKLE2,IKLE3,IKLE4,
     &   NELEM,NELMAX,ICOORD)
!
      USE BIEF, EX_MT08AB => MT08AB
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
      DOUBLE PRECISION X2,X3,Y2,Y3,F1,F2,F3,F4
!
!-----------------------------------------------------------------------
!
      IELMF=SF%ELM
!
!-----------------------------------------------------------------------
!  CASE WHERE F IS OF P1 DISCRETISATION
!-----------------------------------------------------------------------
!
      IF(IELMF.EQ.11) THEN
!
!================================
!  CASE OF DERIVATIVE WRT X =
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
        A12(IELEM) = (Y3-Y2)*(5*F3+14*F2+5*F1)*XMUL/216
        A13(IELEM) = (Y3-Y2)*(14*F3+5*F2+5*F1)*XMUL/216
        A14(IELEM) = (Y3-Y2)*(F3+F2+F1)*XMUL/18
        A21(IELEM) = -Y3*(5*F3+5*F2+14*F1)*XMUL/216
        A23(IELEM) = -Y3*(14*F3+5*F2+5*F1)*XMUL/216
        A24(IELEM) = -Y3*(F3+F2+F1)*XMUL/18
        A31(IELEM) =  Y2*(5*F3+5*F2+14*F1)*XMUL/216
        A32(IELEM) =  Y2*(5*F3+14*F2+5*F1)*XMUL/216
        A34(IELEM) =  Y2*(F3+F2+F1)*XMUL/18
!
!   DIAGONAL TERMS
!   (SUM OF EACH LINE IN THE MATRIX IS 0)
!
        A11(IELEM) = - A21(IELEM) - A31(IELEM)
        A22(IELEM) = - A12(IELEM) - A32(IELEM)
        A33(IELEM) = - A13(IELEM) - A23(IELEM)
!
      ENDDO ! IELEM
!
        ELSEIF(ICOORD.EQ.2) THEN
!
!================================
!  CASE OF DERIVATIVE WRT Y =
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
        A12(IELEM) = (X2-X3)*(5*F3+14*F2+5*F1)*XMUL/216
        A13(IELEM) = (X2-X3)*(14*F3+5*F2+5*F1)*XMUL/216
        A14(IELEM) = (X2-X3)*(F3+F2+F1)*XMUL/18
        A21(IELEM) =  X3*(5*F3+5*F2+14*F1)*XMUL/216
        A23(IELEM) =  X3*(14*F3+5*F2+5*F1)*XMUL/216
        A24(IELEM) =  X3*(F3+F2+F1)*XMUL/18
        A31(IELEM) = -X2*(5*F3+5*F2+14*F1)*XMUL/216
        A32(IELEM) = -X2*(5*F3+14*F2+5*F1)*XMUL/216
        A34(IELEM) = -X2*(F3+F2+F1)*XMUL/18
!
!   DIAGONAL TERMS
!   (SUM OF EACH LINE IN THE MATRIX IS 0)
!
        A11(IELEM) = - A21(IELEM) - A31(IELEM)
        A22(IELEM) = - A12(IELEM) - A32(IELEM)
        A33(IELEM) = - A13(IELEM) - A23(IELEM)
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
!  CASE WHERE F IS OF QUASI-BUBBLE DISCRETISATION
!-----------------------------------------------------------------------
!
      ELSEIF(IELMF.EQ.12) THEN
!
!================================
!  CASE OF DERIVATIVE WRT X =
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
        A12(IELEM) = (F3+2*F4+4*F2+F1)*(Y3-Y2)*XMUL/72
        A13(IELEM) = (4*F3+2*F4+F2+F1)*(Y3-Y2)*XMUL/72
        A14(IELEM) = (F3+3*F4+F2+F1)*(Y3-Y2)*XMUL/36
        A21(IELEM) = -Y3*(F3+2*F4+F2+4*F1)*XMUL/72
        A23(IELEM) = -Y3*(4*F3+2*F4+F2+F1)*XMUL/72
        A24(IELEM) = -Y3*(F3+3*F4+F2+F1)*XMUL/36
        A31(IELEM) =  Y2*(F3+2*F4+F2+4*F1)*XMUL/72
        A32(IELEM) =  Y2*(F3+2*F4+4*F2+F1)*XMUL/72
        A34(IELEM) =  Y2*(F3+3*F4+F2+F1)*XMUL/36
!
!   DIAGONAL TERMS
!   (SUM OF EACH LINE IN THE MATRIX IS 0)
!
        A11(IELEM) = - A21(IELEM) - A31(IELEM)
        A22(IELEM) = - A12(IELEM) - A32(IELEM)
        A33(IELEM) = - A13(IELEM) - A23(IELEM)
!
        ENDDO ! IELEM
!
        ELSEIF(ICOORD.EQ.2) THEN
!
!================================
!  CASE OF DERIVATIVE WRT Y =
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
        A12(IELEM) = (X2-X3)*(F3+2*F4+4*F2+F1)*XMUL/72
        A13(IELEM) = (X2-X3)*(4*F3+2*F4+F2+F1)*XMUL/72
        A14(IELEM) = (X2-X3)*(F3+3*F4+F2+F1)*XMUL/36
        A21(IELEM) =  X3*(F3+2*F4+F2+4*F1)*XMUL/72
        A23(IELEM) =  X3*(4*F3+2*F4+F2+F1)*XMUL/72
        A24(IELEM) =  X3*(F3+3*F4+F2+F1)*XMUL/36
        A31(IELEM) = -X2*(F3+2*F4+F2+4*F1)*XMUL/72
        A32(IELEM) = -X2*(F3+2*F4+4*F2+F1)*XMUL/72
        A34(IELEM) = -X2*(F3+3*F4+F2+F1)*XMUL/36
!
!   DIAGONAL TERMS
!   (SUM OF EACH LINE IN THE MATRIX IS 0)
!
        A11(IELEM) = - A21(IELEM) - A31(IELEM)
        A22(IELEM) = - A12(IELEM) - A32(IELEM)
        A33(IELEM) = - A13(IELEM) - A23(IELEM)
!
        ENDDO ! IELEM
!
        ELSE
!
          WRITE(LU,201) ICOORD
          CALL PLANTE(1)
          STOP
        ENDIF
!
!-----------------------------------------------------------------------
!
      ELSE
        WRITE(LU,101) IELMF
101     FORMAT(1X,'MT08AB (BIEF) :',/,
     &         1X,'DISCRETIZATION OF F : ',1I6,' NOT AVAILABLE')
        CALL PLANTE(1)
        STOP
      ENDIF
!
201       FORMAT(1X,'MT08AB (BIEF) : IMPOSSIBLE COMPONENT ',
     &              1I6,' CHECK ICOORD')
!
!-----------------------------------------------------------------------
!
      RETURN
      END
