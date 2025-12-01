!> @brief COMPUTES THE COEFFICIENTS OF THE FOLLOWING MATRIX:
!!
!! @verbatim
!!                    /            D
!!    A(I,J)=   XMUL /  PSI2(I) *  --( PSI1(J) ) D(OMEGA)
!!                  /OMEGA         DX
!!  ICOORD=2 WOULD GIVE A DERIVATIVE WRT Y
!!  ICOORD=3 WOULD GIVE A DERIVATIVE WRT Z
!!  PSI1: LINEAR
!!  PSI2: LINEAR
!! @endverbatim
!!
!! @warning THE JACOBIAN MUST BE POSITIVE
!!
!! @warning SIGN CHANGED COMPARED TO 3.0
!!
!! @warning TRANSPOSITION COMPARED TO 3.0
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
!! @param[in]     XMUL   MULTIPLICATION FACTOR
!! @param[in]     XEL    ABSCISSAE OF POINTS IN THE MESH, PER ELEMENT
!! @param[in]     YEL    ORDINATES OF POINTS IN THE MESH, PER ELEMENT
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
!! @param[in]     ICOORD 1: DERIVATIVE ALONG X, 2: ALONG Y
      SUBROUTINE MT13AA
     &(  A11 , A12 , A13 ,
     &   A21 , A22 , A23 ,
     &   A31 , A32 , A33 ,
     &   XMUL,XEL,YEL,NELEM,NELMAX,ICOORD)
!
      USE BIEF, EX_MT13AA => MT13AA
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
!
      DOUBLE PRECISION, INTENT(IN) :: XMUL
!
      DOUBLE PRECISION, INTENT(IN) :: XEL(NELMAX,3),YEL(NELMAX,3)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM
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
!   DIAGONAL TERMS
!
      A22(IELEM) =    YEL(IELEM,3) * XSUR6
      A33(IELEM) = -  YEL(IELEM,2) * XSUR6
      A11(IELEM) = - A22(IELEM) - A33(IELEM)
!
!   EXTRADIAGONAL TERMS
!
      A21(IELEM) = A11(IELEM)
      A31(IELEM) = A11(IELEM)
      A32(IELEM) = A22(IELEM)
      A12(IELEM) = A22(IELEM)
      A13(IELEM) = A33(IELEM)
      A23(IELEM) = A33(IELEM)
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
!   DIAGONAL TERMS
!
      A22(IELEM) = - XEL(IELEM,3) * XSUR6
      A33(IELEM) =   XEL(IELEM,2) * XSUR6
      A11(IELEM) = - A22(IELEM) - A33(IELEM)
!
!   EXTRADIAGONAL TERMS
!
      A21(IELEM) = A11(IELEM)
      A31(IELEM) = A11(IELEM)
      A32(IELEM) = A22(IELEM)
      A12(IELEM) = A22(IELEM)
      A13(IELEM) = A33(IELEM)
      A23(IELEM) = A33(IELEM)
!
      ENDDO ! IELEM
!
        ELSE
!
          WRITE(LU,201) ICOORD
201       FORMAT(1X,'MT13AA (BIEF) : IMPOSSIBLE COMPONENT ',
     &              1I6,' CHECK ICOORD')
          CALL PLANTE(0)
          STOP
!
        ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
