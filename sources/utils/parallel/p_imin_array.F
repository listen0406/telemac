!                   ***********************
                    SUBROUTINE P_IMIN_ARRAY
!                   ***********************
!
     &(MYPART, N, VALUES)
!
!***********************************************************************
! PARALLEL   V9P0
!***********************************************************************
!
!brief    Min values from all processes and distributes the result back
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
      INTEGER, INTENT(IN) :: N
      INTEGER, INTENT(IN) :: MYPART(N)
      INTEGER, INTENT(INOUT) :: VALUES(N)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
#if defined HAVE_MPI
      INTEGER IER
!
!-----------------------------------------------------------------------
!
#  ifdef COMPAD
      VALUES=0.D0
      CALL AMPI_ALLREDUCE(MYPART,VALUES,N,AMPI_TYPE,AMPI_OP_MIN,
     &                    COMM,IER)
#  else
      CALL MPI_ALLREDUCE(MYPART,VALUES,N,MPI_INTEGER,MPI_MIN,
     &                   COMM,IER)
#  endif
!
      IF(IER.NE.0) THEN
        WRITE(LU,*) 'P_IMIN: ERROR IN MPI_ALLREDUCE'
        WRITE(LU,*) 'MPI ERROR ',IER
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
