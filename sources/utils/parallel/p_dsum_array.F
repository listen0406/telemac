!> @brief Sum values from all processes and distributes the result back
!!        to all processes
!!
!! @param[in]     MYPART SEND BUFFER
!! @param[in]     N      SIZE IF THE BUFFERS
!! @param[out]    VALUES RECV BUFFER
      SUBROUTINE P_DSUM_ARRAY
     &(MYPART, N, VALUES)
!
      USE DECLARATIONS_PARALLEL
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)  :: N
      DOUBLE PRECISION, INTENT(IN)  :: MYPART(N)
      DOUBLE PRECISION, INTENT(OUT) :: VALUES(N)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
#if defined HAVE_MPI
      INTEGER IERR
!
!-----------------------------------------------------------------------
!
      IERR = 0
      VALUES = 0
      CALL MPI_ALLREDUCE(MYPART,VALUES,N,MPI_DOUBLE_PRECISION,
     &                   MPI_SUM,COMM,IERR)
!
      IF(IERR.NE.0) THEN
        WRITE(LU,*) 'P_DSUM_ARRAY: ERROR IN MPI_ALLREDUCE'
        WRITE(LU,*) 'MPI ERROR ',IERR
        CALL PLANTE(1)
        STOP
      ENDIF
#else
      WRITE(LU,*)'CALL OF P_DSUM_ARRAY IN ITS VOID VERSION'
      VALUES=MYPART
!
!-----------------------------------------------------------------------
!
#endif
!
!-----------------------------------------------------------------------
!
      RETURN
      END
