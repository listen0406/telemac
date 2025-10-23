!> @brief ASSEMBLES MATRICES EXTRA-DIAGONAL TERMS
!!        IN THE CASE OF EDGE-BASED STORAGE.
!!        CASE OF QUASIBUBBLE-QUASIBUBBLE ELEMENT
!!        AND SYMMETRICAL MATRIX.
!!
!! @param[in,out] XM      ASSEMBLED OFF-DIAGONAL TERMS XA12,23,31
!! @param[in]     NSEG11  NUMBER OF SEGMENTS (HERE JOINING LINEAR POINTS)
!! @param[in]     NSEG12  NUMBER OF SEGMENTS (HERE QUADRATIC)
!! @param[in,out] XMT     ELEMENT BY ELEMENT STORAGE OF MATRIX
!! @param[in]     NELMAX  FIRST DIMENSION OF IKLE AND W
!! @param[in]     NELEM   NUMBER OF ELEMENTS IN THE MESH
!! @param[in]     ELTSEG1 FIRST SEGMENT OF A TRIANGLE
!! @param[in]     ELTSEG2 SECOND SEGMENT OF A TRIANGLE
!! @param[in]     ELTSEG3 THIRD SEGMENT OF A TRIANGLE
!! @param[in]     ELTSEG4 FOURTH SEGMENT OF A QUADRATIC TRIANGLE
!! @param[in]     ELTSEG5 FIFTH SEGMENT OF A QUADRATIC TRIANGLE
!! @param[in]     ELTSEG6 SIXTH SEGMENT OF A QUADRATIC TRIANGLE
      SUBROUTINE AS3_1212_S
     &(XM,NSEG11,NSEG12,XMT,NELMAX,NELEM,ELTSEG1,ELTSEG2,ELTSEG3,
     &                                   ELTSEG4,ELTSEG5,ELTSEG6)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER         , INTENT(IN)    :: NELMAX,NELEM,NSEG11,NSEG12
      INTEGER         , INTENT(IN)    :: ELTSEG1(NELMAX)
      INTEGER         , INTENT(IN)    :: ELTSEG2(NELMAX)
      INTEGER         , INTENT(IN)    :: ELTSEG3(NELMAX)
      INTEGER         , INTENT(IN)    :: ELTSEG4(NELMAX)
      INTEGER         , INTENT(IN)    :: ELTSEG5(NELMAX)
      INTEGER         , INTENT(IN)    :: ELTSEG6(NELMAX)
      DOUBLE PRECISION, INTENT(INOUT) :: XMT(NELMAX,*)
      DOUBLE PRECISION, INTENT(INOUT) :: XM(NSEG12)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER ISEG,IELEM
!
!-----------------------------------------------------------------------
!
!  INITIALISES
!
      DO ISEG = 1 , NSEG11
        XM(ISEG) = 0.D0
      ENDDO
!
!  ASSEMBLES PART P1
!
      DO IELEM = 1,NELEM
!       TERM 12
        XM(ELTSEG1(IELEM)) = XM(ELTSEG1(IELEM)) + XMT(IELEM,1)
!       TERM 23
        XM(ELTSEG2(IELEM)) = XM(ELTSEG2(IELEM)) + XMT(IELEM,4)
!       TERM 31
        XM(ELTSEG3(IELEM)) = XM(ELTSEG3(IELEM)) + XMT(IELEM,2)
      ENDDO
!
!  ASSEMBLES QUASIBUBBLE PART
!
      DO IELEM = 1,NELEM
!       TERM 14
        XM(ELTSEG4(IELEM)) = XMT(IELEM,3)
!       TERM 24
        XM(ELTSEG5(IELEM)) = XMT(IELEM,5)
!       TERM 34
        XM(ELTSEG6(IELEM)) = XMT(IELEM,6)
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
