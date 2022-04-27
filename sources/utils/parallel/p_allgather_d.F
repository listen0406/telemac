!                   *************************
                    SUBROUTINE P_ALLGATHER_D
!                   *************************
!
     &(SEND_BUFFER, SEND_COUNT, RECV_BUFFER,
     & RECV_COUNT,  IERR)
!
!***********************************************************************
! PARALLEL   V6P3                                   21/08/2010
!***********************************************************************
!
!brief    Gathers data from all tasks and deliver the combined data to all tasks
!
!warning  THIS ROUTINE MUST BE CALLED BY ALL THE NODES/PROCESSORS,
!+            OTHERWISE THE PROGRAM WILL "HANG"
!
!history  abr (imdc)
!+        22/04/2021
!+
!+   CREATED
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_PARALLEL
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN)    :: SEND_BUFFER(*)
      INTEGER, INTENT(IN)    :: SEND_COUNT
      DOUBLE PRECISION, INTENT(INOUT)   :: RECV_BUFFER(*)
      INTEGER, INTENT(IN)    :: RECV_COUNT(*)
      INTEGER, INTENT(OUT)   :: IERR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IERR = 0
      RECV_BUFFER(1) = 0
#if defined HAVE_MPI
      CALL MPI_ALLGATHER(SEND_BUFFER, SEND_COUNT, MPI_DOUBLE,
     &                   RECV_BUFFER, SEND_COUNT,
     &                    MPI_DOUBLE, COMM, IERR)
!

      IF(IERR.NE.0) THEN
        WRITE(LU,*) 'P_ALLGATHER_D: ERROR IN MPI_ALLGATHER'
        WRITE(LU,*) 'MPI ERROR ',IERR
        CALL PLANTE(1)
        STOP
      ENDIF
      CALL MPI_BARRIER(COMM,IERR)
      IF(IERR.NE.0) THEN
        WRITE(LU,*) 'P_ALLGATHER_D: ERROR IN MPI_BARRIER'
        WRITE(LU,*) 'MPI ERROR ',IERR
        CALL PLANTE(1)
        STOP
      ENDIF
      RETURN
#else
      WRITE(LU,*) 'CALL OF P_ALLGATHER_D '//
     &                         'IN ITS VOID VERSION'
#endif
!
!-----------------------------------------------------------------------
!
      END

