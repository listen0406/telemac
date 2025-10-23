!> @brief DEPRECATED. Use USER_UTIMP instead. Kept for retro
!!        compatibility
!!
!! @param[in]     GRADEBL NUMBER OF FIRST TIME STEP FOR GRAPHIC PRINTOUTS
!! @param[in]     GRAPRDL GRAPHIC PRINTOUT PERIOD
!! @param[in]     LISDEBL NUMBER OF FIRST TIME STEP FOR LISTING PRINTOUTS
!! @param[in]     LISPRDL LISTING PRINTOUT PERIOD
      SUBROUTINE UTIMP
     & (GRADEBL,GRAPRDL,LISDEBL,LISPRDL)
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC3D
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: GRADEBL,GRAPRDL,LISDEBL,LISPRDL
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CALL USER_UTIMP
     & (GRADEBL,GRAPRDL,LISDEBL,LISPRDL)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
