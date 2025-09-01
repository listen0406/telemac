!> @brief COMPUTES THE GRADIENT OF A PIECE-WISE LINEAR FUNCTION IN 2D
!!
!! @param[in,out] GRAZCO TWO COMPONENTS OF THE GRADIENT
!! @param[in]     ZCONV  THE PIECE-WISE LINEAr FUNCTION
!! @param[in]     XEL    ABSCISSAE OF POINTS, PER ELEMENT
!! @param[in]     YEL    ORDINATES OF POINTS, PER ELEMENT
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
      SUBROUTINE GRAD_ZCONV
     &(GRAZCO,ZCONV,XEL,YEL,NELEM,NELMAX)
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NELEM,NELMAX
      DOUBLE PRECISION, INTENT(INOUT) :: GRAZCO(NELMAX,2)
      DOUBLE PRECISION, INTENT(IN)    :: ZCONV(NELMAX,3)
      DOUBLE PRECISION, INTENT(IN)    :: XEL(NELMAX,3),YEL(NELMAX,3)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM
      DOUBLE PRECISION X2,X3,Y2,Y3,G2,G3,DET
!
!-----------------------------------------------------------------------
!
      DO IELEM=1,NELEM
!
        X2 = XEL(IELEM,2)
        X3 = XEL(IELEM,3)
        Y2 = YEL(IELEM,2)
        Y3 = YEL(IELEM,3)
        DET=X2*Y3-X3*Y2
        G2 = ZCONV(IELEM,2)-ZCONV(IELEM,1)
        G3 = ZCONV(IELEM,3)-ZCONV(IELEM,1)
        GRAZCO(IELEM,1)=(G2*Y3-G3*Y2)/DET
        GRAZCO(IELEM,2)=(X2*G3-X3*G2)/DET
!
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
