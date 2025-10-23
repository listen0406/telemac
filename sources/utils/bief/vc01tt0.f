!> @brief COMPUTES THE FOLLOWING VECTOR IN FINITE ELEMENTS:
!!
!! @verbatim
!!                    /
!!    VEC(I) = XMUL  /    PSI(I) * F  D(OMEGA)
!!                  /OMEGA
!!    PSI(I) IS A BASE OF TYPE P1 TETRAHEDRON
!!    F IS A VECTOR OF TYPE IELMF
!! @endverbatim
!!
!! @warning THE JACOBIAN MUST BE POSITIVE
!!
!! @warning THE RESULT IS IN W IN NOT ASSEMBLED FORM - REAL MESH
!!
!! @param[in]     XMUL   MULTIPLICATION COEFFICIENT
!! @param[in]     SF     BIEF_OBJ STRUCTURE OF F
!! @param[in]     F      FUNCTION USED IN THE VECTOR FORMULA
!! @param[in]     X      ABSCISSAE OF POINTS IN THE MESH
!! @param[in]     Y      ORDINATES OF POINTS IN THE MESH
!! @param[in]     Z      ELEVATIONS OF POINTS IN THE MESH
!! @param[in]     IKLE1  FIRST POINT OF TETRAHEDRA
!! @param[in]     IKLE2  SECOND POINT OF TETRAHEDRA
!! @param[in]     IKLE3  THIRD POINT OF TETRAHEDRA
!! @param[in]     IKLE4  FOURTH POINT OF TETRAHEDRA
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
!! @param[in,out] W      RESULT IN NON ASSEMBLED FORM
      SUBROUTINE VC01TT0
     &( XMUL,SF,F,X,Y,Z,
     &  IKLE1,IKLE2,IKLE3,IKLE4,NELEM,NELMAX,W)
!
      USE BIEF, EX_VC01TT0 => VC01TT0
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NELEM,NELMAX
      INTEGER, INTENT(IN) :: IKLE1(NELMAX),IKLE2(NELMAX)
      INTEGER, INTENT(IN) :: IKLE3(NELMAX),IKLE4(NELMAX)
!
      DOUBLE PRECISION, INTENT(IN) :: X(*),Y(*),Z(*)
      DOUBLE PRECISION, INTENT(INOUT) :: W(NELMAX)
      DOUBLE PRECISION, INTENT(IN) :: XMUL
!
!     STRUCTURE OF F AND REAL DATA
!
      TYPE(BIEF_OBJ), INTENT(IN) :: SF
      DOUBLE PRECISION, INTENT(IN) :: F(*)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM,IELMF
      DOUBLE PRECISION XSUR24,COEF,X2,X3,X4,Y2,Y3,Y4,Z2,Z3,Z4
      INTEGER I1,I2,I3,I4
!
!***********************************************************************
!
      IELMF=SF%ELM
!
!-----------------------------------------------------------------------
!
!   F IS LINEAR
!
      IF(IELMF.EQ.30) THEN
!
        XSUR24 = XMUL / 24.D0
!
        DO IELEM = 1 , NELEM
!
          I1 = IKLE1(IELEM)
          I2 = IKLE2(IELEM)
          I3 = IKLE3(IELEM)
          I4 = IKLE4(IELEM)
!
          X2 = X(I2)-X(I1)
          X3 = X(I3)-X(I1)
          X4 = X(I4)-X(I1)
!
          Y2 = Y(I2)-Y(I1)
          Y3 = Y(I3)-Y(I1)
          Y4 = Y(I4)-Y(I1)
!
          Z2 = Z(I2)-Z(I1)
          Z3 = Z(I3)-Z(I1)
          Z4 = Z(I4)-Z(I1)
!
          COEF = XSUR24*
     &          (X2*Y3*Z4-X2*Y4*Z3-Y2*X3*Z4+Y2*X4*Z3+Z2*X3*Y4-Z2*X4*Y3)
!
          W(IELEM) = COEF * F(IELEM)
!
        ENDDO ! IELEM
!
!-----------------------------------------------------------------------
!
      ELSE
!
        WRITE(LU,102) IELMF,SF%NAME
102     FORMAT(1X,'VC01TT0 (BIEF):',/,
     &         1X,'DISCRETISATION OF F : ',1I6,' NOT IMPLEMENTED',/,
     &         1X,'REAL NAME OF F: ',A6)
        CALL PLANTE(1)
        STOP
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
