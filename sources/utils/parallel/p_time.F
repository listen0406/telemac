!                   **********************
                    REAL(KIND=R8) FUNCTION P_TIME
!                   **********************
!
     &()
!
!> @brief TIME OF THE PROCESSOR.
!
      USE DECLARATIONS_PARALLEL
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!-----------------------------------------------------------------------
!
      P_TIME=0.D0
#if defined HAVE_MPI
      P_TIME=MPI_WTIME()
#else
      WRITE(LU,*) 'CALL OF P_TIME IN ITS VOID VERSION'
#endif
!
!-----------------------------------------------------------------------
!
      RETURN
      END
