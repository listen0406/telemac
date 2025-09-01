!> @brief END OF MPI.
      SUBROUTINE P_EXIT
!
      USE DECLARATIONS_PARALLEL
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
#if defined HAVE_MPI
      INTEGER IER
!
!-----------------------------------------------------------------------
!
      WRITE(LU,*) ' '
      WRITE(LU,*) 'EXITING MPI'
      WRITE(LU,*) ' '
!
!     AVOIDS EXITING BEFORE EVERYTHING IS DONE IN OTHER PROCESSORS
!
      CALL MPI_BARRIER(COMM,IER)
!
!     EXITS
!
#  ifdef COMPAD
      CALL AMPI_FINALIZE(IER)
#  else
      CALL MPI_FINALIZE(IER)
#  endif
      IF(IER.NE.0) THEN
        WRITE(LU,*) 'P_EXIT: ERROR IN MPI_FINALIZE'
        WRITE(LU,*) 'MPI ERROR ',IER
        CALL PLANTE(1)
        STOP
      ENDIF
#else
      WRITE(LU,*) 'CALL OF P_EXIT IN ITS VOID VERSION'
#endif
!
!-----------------------------------------------------------------------
!
      RETURN
      END
