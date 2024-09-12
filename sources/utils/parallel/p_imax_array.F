!                   ***********************
                    SUBROUTINE P_IMAX_ARRAY
!                   ***********************
!
     &(MYPART, N, VALUES)
!
!***********************************************************************
! PARALLEL   V9P0
!***********************************************************************
!
!brief    Max values from all processes and distributes the result back
!+        to all processes
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| MYPART         |-->| SEND BUFFER
!| N              |-->| SIZE OF BUFFER
!| VALUES         |-->| RECEIVED BUFFER
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_PARALLEL
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)  :: N
      INTEGER, INTENT(IN)  :: MYPART(N)
      INTEGER, INTENT(OUT) :: VALUES(N)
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
      CALL MPI_ALLREDUCE(MYPART,VALUES,N,MPI_INTEGER,
     &                   MPI_MAX,COMM,IERR)
!
      IF(IERR.NE.0) THEN
        WRITE(LU,*) 'P_IMAX_ARRAY: ERROR IN MPI_ALLREDUCE'
        WRITE(LU,*) 'MPI ERROR ',IERR
        CALL PLANTE(1)
        STOP
      ENDIF
      RETURN
#else
!
      VALUES=MYPART
!
#endif
!
!-----------------------------------------------------------------------
!
      END


