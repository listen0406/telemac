!> @brief READS THE TIDES IN A USER-DEFINED FILE FORMAT.
!!
!! @param[in]     NMAR   LOGICAL UNIT NUMBER OF TIDAL WATER LEVEL FILE
!! @param[in]     FMTMAR TIDAL WATER LEVEL FILE FORMAT
      SUBROUTINE MARUTI
     &(NMAR,FMTMAR)
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_TOMAWAC, EX_MARUTI => MARUTI
      IMPLICIT NONE
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NMAR
      CHARACTER(LEN=8), INTENT(IN)    :: FMTMAR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CALL USER_TIDE(NMAR,FMTMAR)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
