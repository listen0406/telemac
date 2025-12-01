!> @brief SUM OF VALUES FROM ALL THE PROCESSORS.
!!
!! @param[in]     MYPART SEND BUFFER
      INTEGER FUNCTION P_ISUM
     &(MYPART)
!
      USE DECLARATIONS_PARALLEL
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: MYPART
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
#if defined HAVE_MPI
      INTEGER IER
!
!-----------------------------------------------------------------------
      CALL MPI_ALLREDUCE(MYPART,P_ISUM,1,MPI_INTEGER,MPI_SUM,
     &                   COMM,IER)
!
      IF(IER.NE.0) THEN
        WRITE(LU,*) 'P_ISUM: ERROR IN MPI_ALLREDUCE'
        WRITE (LU,*) 'MPI ERROR ',IER
        CALL PLANTE(1)
        STOP
      ENDIF
      RETURN
#else
      WRITE(LU,*) 'CALL OF P_ISUM IN ITS VOID VERSION'
!
      P_ISUM=MYPART
#endif
!
!-----------------------------------------------------------------------
!
      END
