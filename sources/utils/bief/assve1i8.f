!> @brief Assembly loop for a vector of I8 integers.
!!
!! @param[in,out] IX    ASSEMBLED VECTOR
!! @param[in]     IKLE  CONNECTIVITY TABLE
!! @param[in]     IW    WORK ARRAY WITH A NON ASSEMBLED FORM OF THE
!!                      RESULT
!! @param[in]     NELEM NUMBER OF ELEMENTS IN THE MESH
      SUBROUTINE ASSVE1I8
     &(IX, IKLE,IW,NELEM)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER(KIND=K8), INTENT(INOUT) :: IX(*)
      INTEGER         , INTENT(IN)    :: NELEM
      INTEGER         , INTENT(IN)    :: IKLE(NELEM)
      INTEGER(KIND=K8), INTENT(IN)    :: IW(NELEM)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM
!
!-----------------------------------------------------------------------
!
      DO IELEM = 1 , NELEM
        IX(IKLE(IELEM)) = IX(IKLE(IELEM)) + IW(IELEM)
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
