!> @brief COMPUTES THE COEFFICIENTS OF THE FOLLOWING MATRIX:
!!
!! @verbatim
!!  EXAMPLE WITH ICOORD = 1
!!                  /           D
!! A(I,J)= XMUL *  /  PSI1(I) * --( PSI2(J) ) D(OMEGA)
!!                /OMEGA        DX
!!  ICOORD=2 WOULD GIVE A DERIVATIVE WRT Y
!!  PSI1: BASES OF TYPE P2 TRIANGLE
!!  PSI2: BASES OF TYPE P1 TRIANGLE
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
!! @param[in,out] A51    ELEMENT (5,1) OF THE MATRIX
!! @param[in,out] A52    ELEMENT (5,2) OF THE MATRIX
!! @param[in,out] A53    ELEMENT (5,3) OF THE MATRIX
!! @param[in,out] A61    ELEMENT (6,1) OF THE MATRIX
!! @param[in,out] A62    ELEMENT (6,2) OF THE MATRIX
!! @param[in,out] A63    ELEMENT (6,3) OF THE MATRIX
!! @param[in]     XMUL   MULTIPLICATION FACTOR
!! @param[in]     XEL    ABSCISSAE OF POINTS IN THE MESH, PER ELEMENT
!! @param[in]     YEL    ORDINATES OF POINTS IN THE MESH, PER ELEMENT
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
!! @param[in]     ICOORD 1: DERIVATIVE ALONG X, 2: ALONG Y
      SUBROUTINE MT13CA
     &(  A11 , A12 , A13 ,
     &   A21 , A22 , A23 ,
     &   A31 , A32 , A33 ,
     &   A41 , A42 , A43 ,
     &   A51 , A52 , A53 ,
     &   A61 , A62 , A63 ,
     &   XMUL,XEL,YEL,NELEM,NELMAX,ICOORD)
!
      USE BIEF!, EX_MT13CA => MT13CA
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NELEM,NELMAX,ICOORD
!
      DOUBLE PRECISION, INTENT(INOUT) :: A11(*),A12(*),A13(*)
      DOUBLE PRECISION, INTENT(INOUT) :: A21(*),A22(*),A23(*)
      DOUBLE PRECISION, INTENT(INOUT) :: A31(*),A32(*),A33(*)
      DOUBLE PRECISION, INTENT(INOUT) :: A41(*),A42(*),A43(*)
      DOUBLE PRECISION, INTENT(INOUT) :: A51(*),A52(*),A53(*)
      DOUBLE PRECISION, INTENT(INOUT) :: A61(*),A62(*),A63(*)
!
      DOUBLE PRECISION, INTENT(IN) :: XMUL
!
      DOUBLE PRECISION, INTENT(IN) :: XEL(NELMAX,3),YEL(NELMAX,3)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM
      DOUBLE PRECISION X2,X3,Y2,Y3
      DOUBLE PRECISION XSUR6
!
!-----------------------------------------------------------------------
!
      XSUR6 = XMUL/6.D0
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
        A12(IELEM) = 0.D0
        A13(IELEM) = 0.D0
        A21(IELEM) = 0.D0
        A23(IELEM) = 0.D0
        A31(IELEM) = 0.D0
        A32(IELEM) = 0.D0
        A42(IELEM) =   Y3*XSUR6
        A43(IELEM) = - Y2*XSUR6
        A41(IELEM) = - A42(IELEM) - A43(IELEM)
        A51(IELEM) =   A41(IELEM)
        A52(IELEM) =   A42(IELEM)
        A53(IELEM) =   A43(IELEM)
        A61(IELEM) =   A41(IELEM)
        A62(IELEM) =   A42(IELEM)
        A63(IELEM) =   A43(IELEM)
!
!   DIAGONAL TERMS
!
        A11(IELEM) = 0.D0
        A22(IELEM) = 0.D0
        A33(IELEM) = 0.D0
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
        A12(IELEM) = 0.D0
        A13(IELEM) = 0.D0
        A21(IELEM) = 0.D0
        A23(IELEM) = 0.D0
        A31(IELEM) = 0.D0
        A32(IELEM) = 0.D0
        A42(IELEM) = - X3*XSUR6
        A43(IELEM) =   X2*XSUR6
        A41(IELEM) = - A42(IELEM) - A43(IELEM)
        A51(IELEM) =   A41(IELEM)
        A52(IELEM) =   A42(IELEM)
        A53(IELEM) =   A43(IELEM)
        A61(IELEM) =   A41(IELEM)
        A62(IELEM) =   A42(IELEM)
        A63(IELEM) =   A43(IELEM)
!
!   DIAGONAL TERMS
!
        A11(IELEM) = 0.D0
        A22(IELEM) = 0.D0
        A33(IELEM) = 0.D0
!
        ENDDO ! IELEM
!
        ELSE
!
          WRITE(LU,201) ICOORD
          CALL PLANTE(1)
!
        ENDIF
!
201     FORMAT(1X,'MT13CA (BIEF) : IMPOSSIBLE COMPONENT ',
     &         1I6,' CHECK ICOORD')
!
!-----------------------------------------------------------------------
!
      RETURN
      END
