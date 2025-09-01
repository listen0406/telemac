!> @brief GOES FROM A VECTOR BY POINTS TO A VECTOR BY ELEMENTS.
!!        CASE OF A P1 TRIANGLE.
!!
!! @param[in,out] XEL    SAME VECTOR DEFINED PER ELEMENT
!! @param[in]     X      VECTOR DEFINED PER POINT
!! @param[in]     IKLE   CONNECTIVITY TABLE
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
!! @param[in]     NELEM  NUMBER OF ELEMENTS
      SUBROUTINE PTEL11
     &(XEL,X,IKLE,NELMAX,NELEM)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NELEM,NELMAX,IKLE(NELMAX,3)
!
!-----------------------------------------------------------------------
!
!     VECTORS STRUCTURES
!
      DOUBLE PRECISION, INTENT(IN)    :: X(*)
      DOUBLE PRECISION, INTENT(INOUT) :: XEL(NELMAX,3)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM
!
!-----------------------------------------------------------------------
!
      DO IELEM = 1,NELEM
!
        XEL(IELEM,1)=X(IKLE(IELEM,1))
        XEL(IELEM,2)=X(IKLE(IELEM,2))
        XEL(IELEM,3)=X(IKLE(IELEM,3))
!
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
