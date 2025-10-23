!> @brief SUM OF VALUES FROM ALL THE PROCESSORS.
!!
!! @param[in]     MYPART SEND BUFFER
      DOUBLE PRECISION FUNCTION P_DSUM
     &(MYPART)
!
      USE DECLARATIONS_PARALLEL
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN) :: MYPART
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
#if defined HAVE_MPI
      INTEGER IER
!
!-----------------------------------------------------------------------
!
#  ifdef COMPAD
      P_DSUM=0.D0
      CALL AMPI_ALLREDUCE(MYPART,P_DSUM,1,AMPI_TYPE,
     &                    AMPI_OP_SUM,COMM,IER)
#  else
      CALL MPI_ALLREDUCE(MYPART,P_DSUM,1,MPI_DOUBLE_PRECISION,
     &                   MPI_SUM,COMM,IER)
#  endif
!
      IF(IER.NE.0) THEN
        WRITE(LU,*) 'P_DSUM: ERROR IN MPI_ALLREDUCE'
        WRITE(LU,*) 'MPI ERROR: ',IER
        CALL PLANTE(1)
        STOP
      ENDIF
      RETURN
#else
      WRITE(LU,*) 'CALL OF P_DSUM IN ITS VOID VERSION'
!
      P_DSUM=MYPART
!
#endif
!
!-----------------------------------------------------------------------
!
      RETURN
      END
