!> @brief ADDS A SECTION TO THE VERTICAL SORTING PROFILE
!!        WITH 0 STRENGTH
!!
!! @param[in]     J Index of a point in mesh
      SUBROUTINE CVSP_ADD_SECTION
     &(J)
!
      USE DECLARATIONS_GAIA
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: J
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER  I
!
!-----------------------------------------------------------------------
!
      PRO_MAX(J)  = PRO_MAX(J) + 2
!
      DO I=1,NSICLA
        PRO_D(J,PRO_MAX(J),I) = PRO_D(J,PRO_MAX(J)-2,I)
        PRO_F(J,PRO_MAX(J),I) = 0.D0
        PRO_D(J,PRO_MAX(J)-1,I) = PRO_D(J,PRO_MAX(J)-2,I)
        PRO_F(J,PRO_MAX(J)-1,I) = 0.D0
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE CVSP_ADD_SECTION
