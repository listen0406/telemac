!> @brief ASSEMBLES MATRICES EXTRA-DIAGONAL TERMS
!!        IN THE CASE OF EDGE-BASED STORAGE.
!!        CASE OF LINEAR-LINEAR ELEMENT
!!        AND SYMMETRICAL MATRIX.
!!
!! @param[in,out] XM      ASSEMBLED OFF-DIAGONAL TERMS XA12,23,31
!! @param[in]     NSEG1   NUMBER OF SEGMENTS (HERE JOINING LINEAR POINTS)
!! @param[in,out] XMT     ELEMENT BY ELEMENT STORAGE OF MATRIX
!! @param[in]     NELMAX  FIRST DIMENSION OF IKLE AND W
!! @param[in]     NELEM   NUMBER OF ELEMENTS IN THE MESH
!! @param[in]     ELTSEG1 FIRST SEGMENT OF A TRIANGLE
!! @param[in]     ELTSEG2 SECOND SEGMENT OF A TRIANGLE
!! @param[in]     ELTSEG3 THIRD SEGMENT OF A TRIANGLE
      SUBROUTINE AS3_1111_S
     &(XM,NSEG1,XMT,NELMAX,NELEM,ELTSEG1,ELTSEG2,ELTSEG3)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER         , INTENT(IN)    :: NELMAX,NELEM,NSEG1
      INTEGER         , INTENT(IN)    :: ELTSEG1(NELMAX)
      INTEGER         , INTENT(IN)    :: ELTSEG2(NELMAX)
      INTEGER         , INTENT(IN)    :: ELTSEG3(NELMAX)
      DOUBLE PRECISION, INTENT(INOUT) :: XMT(NELMAX,*)
      DOUBLE PRECISION, INTENT(INOUT) :: XM(NSEG1)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER ISEG,IELEM
!
!-----------------------------------------------------------------------
!
!  INITIALISES
!
      DO ISEG = 1 , NSEG1
        XM(ISEG) = 0.D0
      ENDDO
!
!  ASSEMBLES
!
      DO IELEM = 1,NELEM
        XM(ELTSEG1(IELEM)) = XM(ELTSEG1(IELEM)) + XMT(IELEM,1)
        XM(ELTSEG2(IELEM)) = XM(ELTSEG2(IELEM)) + XMT(IELEM,3)
        XM(ELTSEG3(IELEM)) = XM(ELTSEG3(IELEM)) + XMT(IELEM,2)
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
