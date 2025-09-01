!> @brief MINIMUM VALUE FROM ALL THE PROCESSORS.
!!
!! @param[in]     MYPART SEND BUFFER
      INTEGER FUNCTION P_IMIN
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
!
      CALL MPI_ALLREDUCE(MYPART,P_IMIN,1,MPI_INTEGER,MPI_MIN,
     &                   COMM,IER)
!
      IF(IER.NE.0) THEN
        WRITE(LU,*) 'P_IMIN: ERROR IN MPI_ALLREDUCE'
        WRITE(LU,*) 'MPI ERROR ',IER
        CALL PLANTE(1)
        STOP
      ENDIF
      RETURN
#else
      WRITE(LU,*) 'CALL OF P_IMIN IN ITS VOID VERSION'
!
      P_IMIN=MYPART
!
#endif
!
!-----------------------------------------------------------------------
!
      END
