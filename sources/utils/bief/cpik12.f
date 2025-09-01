!> @brief EXTENDS THE CONNECTIVITY TABLE.
!!        CASE OF AN EXTENSION TO QUASI-BUBBLE ELEMENTS.
!!
!! @param[in,out] IKLE   CONNECTIVITY TABLE
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
!! @param[in]     NPOIN  NUMBER OF POINTS IN THE MESH
      SUBROUTINE CPIK12
     &(IKLE,NELEM,NELMAX,NPOIN)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)    :: NELEM,NELMAX,NPOIN
      INTEGER, INTENT(INOUT) :: IKLE(NELMAX,4)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM
!
!-----------------------------------------------------------------------
!
      DO IELEM = 1 , NELEM
!
        IKLE(IELEM,4) = NPOIN + IELEM
!
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
