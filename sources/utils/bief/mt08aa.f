!> @brief COMPUTES THE COEFFICIENTS OF THE FOLLOWING MATRIX:
!!
!! @verbatim
!!  EXAMPLE WITH ICOORD = 1
!!                  /                     D
!!  A(I,J)=-XMUL   /  PSI2(J) *    F    * --( PSI1(I) ) D(OMEGA)
!!                /OMEGA                  DX
!!  BEWARE THE MINUS SIGN !!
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
!! @param[in,out] A21    ELEMENT (2,1) OF THE MATRIX
!! @param[in,out] A22    ELEMENT (2,2) OF THE MATRIX
!! @param[in,out] A23    ELEMENT (2,3) OF THE MATRIX
!! @param[in,out] A31    ELEMENT (3,1) OF THE MATRIX
!! @param[in,out] A32    ELEMENT (3,2) OF THE MATRIX
!! @param[in,out] A33    ELEMENT (3,3) OF THE MATRIX
!! @param[in]     XMUL   MULTIPLICATION FACTOR
!! @param[in]     SF     STRUCTURE OF FUNCTIONS F
!! @param[in]     F      FUNCTION USED IN THE FORMULA
!! @param[in]     XEL    ABSCISSAE OF POINTS IN THE MESH, PER ELEMENT
!! @param[in]     YEL    ORDINATES OF POINTS IN THE MESH, PER ELEMENT
!! @param[in]     IKLE1  FIRST POINTS OF TRIANGLES
!! @param[in]     IKLE2  SECOND POINTS OF TRIANGLES
!! @param[in]     IKLE3  THIRD POINTS OF TRIANGLES
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
!! @param[in]     ICOORD 1: DERIVATIVE ALONG X, 2: ALONG Y
      SUBROUTINE MT08AA
     &(  A11 , A12 , A13 ,
     &   A21 , A22 , A23 ,
     &   A31 , A32 , A33 ,
     &   XMUL,SF,F,XEL,YEL,IKLE1,IKLE2,IKLE3,NELEM,NELMAX,ICOORD)
!
      USE BIEF, EX_MT08AA => MT08AA
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NELEM,NELMAX,ICOORD
      INTEGER, INTENT(IN) :: IKLE1(NELMAX),IKLE2(NELMAX),IKLE3(NELMAX)
!
      DOUBLE PRECISION, INTENT(INOUT) :: A11(*),A12(*),A13(*)
      DOUBLE PRECISION, INTENT(INOUT) :: A21(*),A22(*),A23(*)
      DOUBLE PRECISION, INTENT(INOUT) :: A31(*),A32(*),A33(*)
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
      DOUBLE PRECISION SUR24,X2,X3,Y2,Y3,F1,F2,F3,F123
!
!-----------------------------------------------------------------------
!
      SUR24 = XMUL/24.D0
!
!-----------------------------------------------------------------------
!
      IELMF=SF%ELM
!
!  CASE WHERE F IS OF P1 DISCRETISATION
!
      IF((IELMF.EQ.11).OR.(IELMF.EQ.12)) THEN
!
! TH
! SAME MATRIX IF F IS QUASI-BUBBLE
! TH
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
      F1  =  F(IKLE1(IELEM)) * SUR24
      F2  =  F(IKLE2(IELEM)) * SUR24
      F3  =  F(IKLE3(IELEM)) * SUR24
      F123 = F1 + F2 + F3
!
!   EXTRADIAGONAL TERMS
!
      A12(IELEM) = (Y3-Y2) * (  F123 + F2  )
      A13(IELEM) = (Y3-Y2) * (  F123 + F3  )
      A23(IELEM) =  Y3     * ( -F123 - F3  )
      A21(IELEM) =  Y3     * ( -F123 - F1  )
      A31(IELEM) =     Y2  * (  F123 + F1  )
      A32(IELEM) =     Y2  * (  F123 + F2  )
!
!   DIAGONAL TERMS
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
      F1  =  F(IKLE1(IELEM)) * SUR24
      F2  =  F(IKLE2(IELEM)) * SUR24
      F3  =  F(IKLE3(IELEM)) * SUR24
      F123 = F1 + F2 + F3
!
!   EXTRADIAGONAL TERMS
!
      A12(IELEM) = (X2-X3) * (  F123 + F2  )
      A13(IELEM) = (X2-X3) * (  F123 + F3  )
      A23(IELEM) =     X3  * (  F123 + F3  )
      A21(IELEM) =     X3  * (  F123 + F1  )
      A31(IELEM) =  X2     * ( -F123 - F1  )
      A32(IELEM) =  X2     * ( -F123 - F2  )
!
!   DIAGONAL TERMS
!
      A11(IELEM) = -A21(IELEM) -A31(IELEM)
      A22(IELEM) = -A12(IELEM) -A32(IELEM)
      A33(IELEM) = -A13(IELEM) -A23(IELEM)
!
      ENDDO ! IELEM
!
        ELSE
!
          WRITE(LU,201) ICOORD
201       FORMAT(1X,'MT08AA (BIEF) : IMPOSSIBLE COMPONENT ',
     &              1I6,' CHECK ICOORD')
          CALL PLANTE(1)
        ENDIF
!
!     ELSEIF(IELMF.EQ. ) THEN
!     OTHER TYPES OF FUNCTIONS F
!
!-----------------------------------------------------------------------
!
      ELSE
        WRITE(LU,101) IELMF
101     FORMAT(1X,'MT08AA (BIEF) :',/,
     &         1X,'DISCRETIZATION OF F : ',1I6,' NOT AVAILABLE')
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
