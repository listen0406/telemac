!> @brief SYNCHRONISES ALL THE PROCESSORS.
!!
!! @warning THIS ROUTINE MUST BE CALLED BY ALL THE NODES/PROCESSORS,
!!          OTHERWISE THE PROGRAM WILL "HANG"
      SUBROUTINE P_SYNC
!
      USE DECLARATIONS_PARALLEL
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
      INTEGER IER
!
!-----------------------------------------------------------------------
!
      IER = 0
#if defined HAVE_MPI
      CALL MPI_BARRIER(COMM,IER)
!
      IF(IER.NE.0) THEN
        WRITE(LU,*) 'P_SYNC: ERROR IN MPI_BARRIER'
        WRITE(LU,*) 'MPI ERROR ',IER
        CALL PLANTE(1)
        STOP
      ENDIF
      RETURN
#else
      WRITE(LU,*) 'CALL OF P_SYNC IN ITS VOID VERSION'
      STOP
#endif
!
!-----------------------------------------------------------------------
!
      END
