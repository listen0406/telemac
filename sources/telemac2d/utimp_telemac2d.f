!> @brief DEPRECATED KEPT FOR RETRO COMPATIBILITY USE
!!        USER_UTIMP_TELEMAC2D INSTEAD
!!
!! @param[in]     LTL     CURRENT TIME STEP
!! @param[in]     ATL     TIME OF TIME STEP, IN SECONDS
!! @param[in]     GRADEBL FIRST TIME STEP FOR GRAPHIC OUTPUTS
!! @param[in]     GRAPRDL PERIOD OF GRAPHIC OUTPUTS
!! @param[in]     LISDEBL FIRST TIME STEP FOR LISTING OUTPUTS
!! @param[in]     LISPRDL PERIOD OF LISTING OUTPUTS
      SUBROUTINE UTIMP_TELEMAC2D
     &(LTL,ATL,GRADEBL,GRAPRDL,LISDEBL,LISPRDL)
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC2D
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN) :: ATL
      INTEGER, INTENT(IN) :: LTL,GRADEBL,GRAPRDL,LISDEBL,LISPRDL
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CALL USER_UTIMP_TELEMAC2D
     &(LTL,ATL,GRADEBL,GRAPRDL,LISDEBL,LISPRDL)
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE UTIMP_TELEMAC2D
