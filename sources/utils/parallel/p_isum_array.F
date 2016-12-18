!                    ***********************
                     SUBROUTINE P_ISUM_ARRAY
!                    ***********************
!
     &(SEND_BUFFER, RECV_BUFFER, NCOUNT, IERR)
!
!***********************************************************************
! PARALLEL   V6P1                                   21/08/2010
!***********************************************************************
!
!brief    SUM VALUES FROM ALL PROCESSES AND DISTRIBUTES THE RESULT BACK TO ALL PROCESSES
!
!history  AUDOUIN YOANN
!+        25/04/2013
!+
!+   CREATED
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| SEND_BUFFER       |-->| SEND BUFFER.
!| RECV_BUFFER       |<--| RECV BUFFER.
!| NCOUNT            |-->| SIZE IF THE BUFFERS
!| IERR              |<--| RETURN VALUE OF THE MPI_FUNCTION
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_PARALLEL
      USE DECLARATIONS_SPECIAL
!! COMPAD-DCO-USEMPIMOD  BEGIN  JR2016
!!   Allow the use of mpi module
#ifdef  HAVE_MPI_MOD
      USE MPI
#endif  HAVE_MPI_MOD
!! COMPAD-DCO-USEMPIMOD  END    JR2016 
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)  :: NCOUNT
      INTEGER, INTENT(IN)  :: SEND_BUFFER(NCOUNT)
      INTEGER, INTENT(OUT) :: RECV_BUFFER(NCOUNT)
      INTEGER, INTENT(OUT) :: IERR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!-----------------------------------------------------------------------
!
      IERR = 0
      RECV_BUFFER = 0
#if defined (HAVE_MPI)
!! COMPAD-DCO-MPILOG  BEGIN  JR2016
      WRITE(LU,*) 'COMPAD  ::  p_isum_array.F (IN) :: '
!! COMPAD-DCO-MPILOG  END  JR2016
      CALL MPI_ALLREDUCE(SEND_BUFFER,RECV_BUFFER,NCOUNT,MPI_INTEGER,
     &                   MPI_SUM,COMM,IERR)
!
      IF(IERR.NE.0) THEN
        IF(LNG.EQ.1) WRITE(LU,*)
     &           'P_ISUM_ARRAY: ERREUR DANS MPI_ALLREDUCE'
        IF(LNG.EQ.2) WRITE(LU,*) 'P_ISUM_ARRAY: ERROR IN MPI_ALLREDUCE'
        WRITE (LU,*) 'MPI ERROR ',IERR
        CALL PLANTE(1)
        STOP
      ENDIF
#else
      IF(LNG.EQ.1) WRITE(LU,*) 'APPEL DE P_ISUM_ARRAY VERSION VIDE'
      IF(LNG.EQ.2) WRITE(LU,*)'CALL OF P_ISUM_ARRAY IN ITS VOID VERSION'
!
!-----------------------------------------------------------------------
!
#endif
!
!-----------------------------------------------------------------------
!
      RETURN
      END

