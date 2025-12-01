!> @brief WAITS FOR A PERIOD OF TIME: ISEC IN SECONDS.
!!
!! @note PLEASE ADD OR REMOVE COMMENTS ACCORDING TO YOUR COMPILER
!!
!! @param[in]     ISEC THE LAPSE OF TIME TO WAIT
      SUBROUTINE ATTEND(ISEC)
!
      IMPLICIT NONE
!-----------------------------------------------------------------------
!     VERSION F90 STANDARD
!-----------------------------------------------------------------------
!
      INTEGER, INTENT(IN) :: ISEC
      INTEGER T1,T2
      INTEGER  TIME_IN_SECONDS
      EXTERNAL TIME_IN_SECONDS
      T1 = TIME_IN_SECONDS()
      T2 = T1
!                            .AND. : WHEN CLOCK RESET TO ZERO
      DO WHILE (T2.LT.T1+ISEC.AND.T2.GE.T1)
        T2 = TIME_IN_SECONDS()
      END DO
!
!-----------------------------------------------------------------------
!     VERSION F95 NAG
!-----------------------------------------------------------------------
!
!     USE F90_UNIX_PROC
!     INTEGER, INTENT(IN) :: ISEC
!     CALL SLEEP(ISEC)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
