!> @brief MINIMUM VALUE FROM ALL THE PROCESSORS.
!!
!! @param[in]     MYPART SEND BUFFER
      DOUBLE PRECISION FUNCTION P_DMIN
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
      P_DMIN=0.D0
      CALL AMPI_ALLREDUCE(MYPART,P_DMIN,1,AMPI_TYPE,AMPI_OP_MIN,
     &                    COMM,IER)
#  else
      CALL MPI_ALLREDUCE(MYPART,P_DMIN,1,MPI_DOUBLE_PRECISION,MPI_MIN,
     &                   COMM,IER)
#  endif
!
      IF(IER.NE.0) THEN
        WRITE(LU,*) 'P_DMIN: ERROR IN MPI_ALLREDUCE'
        WRITE(LU,*) 'MPI ERROR ',IER
        CALL PLANTE(1)
        STOP
      ENDIF
      RETURN
#else
!
      P_DMIN=MYPART
!
#endif
!
!-----------------------------------------------------------------------
!
      END
