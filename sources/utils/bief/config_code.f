!> @brief RESETS CORRESPONDING LOGICAL UNITS AND FILE NAMES
!!        WHEN THERE ARE SEVERAL PROGRAMS COUPLED.
!!
!! @param[in]     ICODE CODE NUMBER IN CASE OF COUPLING
      SUBROUTINE CONFIG_CODE
     &(ICODE)
!
      USE BIEF, EX_CONFIG_CODE => CONFIG_CODE
      USE DECLARATIONS_TELEMAC
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER , INTENT(IN)    :: ICODE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     SETS NAME OF CURRENT CODE
!
      NAMECODE = NNAMECODE(ICODE)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
