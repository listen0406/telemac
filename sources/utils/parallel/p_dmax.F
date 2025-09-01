!> @brief MAXIMUM VALUE FROM ALL THE PROCESSORS.
!!
!! @param[in]     MYPART SEND BUFFER
      DOUBLE PRECISION FUNCTION P_DMAX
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
      P_DMAX=0.D0
      CALL AMPI_ALLREDUCE(MYPART,P_DMAX,1,AMPI_TYPE,AMPI_OP_MAX,
     &                    COMM,IER)
#  else
      CALL MPI_ALLREDUCE(MYPART,P_DMAX,1,MPI_DOUBLE_PRECISION,MPI_MAX,
     &                   COMM,IER)
#  endif
!
      IF(IER.NE.0) THEN
        WRITE(LU,*) 'P_DMAX: ERROR IN MPI_ALLREDUCE'
        WRITE(LU,*) 'MPI ERROR ',IER
        CALL PLANTE(1)
        STOP
      ENDIF
      RETURN
#else
!
      P_DMAX=MYPART
!
#endif
!
!-----------------------------------------------------------------------
!
      END
