!> @brief PRINTS OUT SPECIFIC RESULTS
!!        (SEE THE LIST OF VARIABLES IN DECLARATIONS_TELEMAC3D).
!!        FOR BIEF_OBJ STRUCTURES, THE DOUBLE PRECISION ARRAY
!!        IS IN COMPONENT R, E.G. U%R FOR THE VELOCITY.
!!
!! @param[in]     GRADEBL NUMBER OF FIRST TIME STEP FOR GRAPHIC PRINTOUTS
!! @param[in]     GRAPRDL GRAPHIC PRINTOUT PERIOD
!! @param[in]     LISDEBL NUMBER OF FIRST TIME STEP FOR LISTING PRINTOUTS
!! @param[in]     LISPRDL LISTING PRINTOUT PERIOD
      SUBROUTINE USER_UTIMP
     & (GRADEBL,GRAPRDL,LISDEBL,LISPRDL)
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC3D
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: GRADEBL,GRAPRDL,LISDEBL,LISPRDL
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
      END
