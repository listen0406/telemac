!> @brief WRITES OUT ADDITIONAL OUTPUT REQUIRED BY THE USER.
!!
!! @note THIS SUBROUTINE IS CALLED IN THE SAME PLACES AS THE
!!       MAIN TELEMAC2D OUTPUT SUBROUTINE (NAMED DESIMP),
!!       I.E. CALLED TWICE:
!!
!! @note (1) ONCE PER RUN, WHEN LTL==0, INDEPENDENTLY OF WHETHER
!!       'OUTPUT OF INITIAL CONDITIONS : YES' IS SET OR NOT
!!
!! @note (2) EACH TIME STEP JUST AFTER DESIMP-OUTPUT
!!
!! @param[in]     LTL     CURRENT TIME STEP
!! @param[in]     ATL     TIME OF TIME STEP, IN SECONDS
!! @param[in]     GRADEBL FIRST TIME STEP FOR GRAPHIC OUTPUTS
!! @param[in]     GRAPRDL PERIOD OF GRAPHIC OUTPUTS
!! @param[in]     LISDEBL FIRST TIME STEP FOR LISTING OUTPUTS
!! @param[in]     LISPRDL PERIOD OF LISTING OUTPUTS
      SUBROUTINE USER_UTIMP_TELEMAC2D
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
!
!-----------------------------------------------------------------------
!
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE
