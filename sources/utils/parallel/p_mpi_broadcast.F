!                   *************************
                    SUBROUTINE P_MPI_BROADCAST
!                   *************************
!
     &          (BUFFER,NSEND,IERR,ROOT)
!
!***********************************************************************
! PARALLEL   V6P2                                   21/08/2010
!***********************************************************************
!
!brief    CALLS FUNCTION MPI_BROADCAST
!
!history  WA BREUGEM (IMDC)
!+        30/07/2021
!+        V8P1
!+
!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| BUFFER        |<--| SEND AND RECEIVE BUFFER
!| NSEND         |-->| SPECIFIES THE NUMBER OF ELEMENTS TO SEND TO EACH
!|               |   | PROCESSOR
!| IERR          |<--| ERROR VALUE
!| ROOT_ID       |-->| NUMER OF THE PROCESRO SENIDNG THE DATA (DEFAULT IS 0)
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_PARALLEL
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(INOUT) :: BUFFER(*)
      INTEGER, INTENT(INOUT) :: IERR
      INTEGER, INTENT(IN)    :: NSEND
      INTEGER, INTENT(IN)    :: ROOT

!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!


      IERR = 0
#if defined HAVE_MPI
      CALL MPI_BCAST(BUFFER,NSEND,MPI_DOUBLE,ROOT,COMM,IERR)
!
      IF(IERR.NE.0) THEN
        WRITE(LU,*) 'P_MPI_BROADCAST:'
        WRITE(LU,*) 'MPI ERROR ',IERR
        CALL PLANTE(1)
        STOP
      ENDIF
      RETURN
#else
      WRITE(LU,*) 'CALL OF P_MPI_BROADCAST VOID VERSION'
#endif
!
!-----------------------------------------------------------------------
!
      END
