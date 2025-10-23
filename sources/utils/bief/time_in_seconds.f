!> @brief MACHINE TIME IN SECONDS.
      INTEGER FUNCTION TIME_IN_SECONDS
     &()
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
      INTEGER TEMPS,PARSEC
!
!----------------------------------------------------------------------
!
      CALL SYSTEM_CLOCK(COUNT=TEMPS,COUNT_RATE=PARSEC)
      TIME_IN_SECONDS = TEMPS / PARSEC
!
!----------------------------------------------------------------------
!
      RETURN
      END
