!> @brief WAITS AT THE END OF PARACO.
!!
!! @param[in,out] IBUF ARRAY OF REQUESTS
!! @param[in]     NB   LISTS LENGTH
      SUBROUTINE P_WAIT_PARACO
     &(IBUF,NB)
!
      USE DECLARATIONS_PARALLEL
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER,INTENT(INOUT) :: IBUF(*)
      INTEGER,INTENT(IN)    :: NB
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
#if defined HAVE_MPI
      INTEGER IER
!
!-----------------------------------------------------------------------
!
      IF(NB.GT.100) THEN
        WRITE(LU,*) 'WAIT_PARACO:'
        WRITE(LU,*) 'DIMENSION OF WAIT_REQ TOO SMALL'
        CALL PLANTE(1)
        STOP
      ENDIF
!
#  if defined COMPAD
      CALL AMPI_WAITALL(NB,IBUF,WAIT_REQ_PARACO,IER)
#  else
      CALL MPI_WAITALL(NB,IBUF,WAIT_REQ_PARACO,IER)
#  endif
!
      IF(IER.NE.0) THEN
        WRITE(LU,*) 'WAIT_PARACO:'
        WRITE(LU,*) 'MPI ERROR ',IER
        CALL PLANTE(1)
        STOP
      ENDIF
#else
      WRITE(LU,*) 'CALL OF P_WAIT_PARACO IN VOID VERSION'
#endif
!
!----------------------------------------------------------------------
!
      RETURN
      END
