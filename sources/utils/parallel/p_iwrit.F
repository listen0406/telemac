!> @brief EXCHANGES VALUES BETWEEN PROCESSORS.
!!
!! @param[in]     BUFFER DATA BUFFER TO SEND
!! @param[in]     N      NUMBER OF ELEMENTS TO SEND
!! @param[in]     BYTES  SIZE OF AN ELEMENT IN BYTES
!! @param[in]     DEST   ID OF THE DESTINATION
!! @param[in]     ITAG   MESSAGE TAG
!! @param[in,out] IREQ   REQUEST NUMBER
      SUBROUTINE P_IWRIT
     &(BUFFER,N,BYTES,DEST,ITAG,IREQ)
!
      USE DECLARATIONS_PARALLEL
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     DISTINGUISHING THE NUMBER OF ELEMENTS AND THEIR SIZE
      INTEGER, INTENT(IN)          :: N, BYTES,DEST,ITAG
      INTEGER, INTENT(INOUT)       :: IREQ
      DOUBLE PRECISION, INTENT(IN) :: BUFFER(*)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
#if defined HAVE_MPI
      INTEGER IER
!
!-----------------------------------------------------------------------
!

!      DISTINGUISHING THE NUMBER OF ELEMENTS AND THEIR SIZE
!      NBYTES = N * MPI_SIZEOF_COMPAD_TYPE( ier )
#  ifdef COMPAD
      CALL AMPI_ISEND(BUFFER,N,AMPI_TYPE,DEST,ITAG,
     &                COMM,IREQ,IER)
#  else
      CALL MPI_ISEND(BUFFER,N*BYTES,MPI_BYTE,DEST,ITAG,
     &                COMM,IREQ,IER)
#  endif
!
      IF(IER.NE.0) THEN
        WRITE(LU,*) 'P_IWRIT: ERROR IN MPI_ISEND'
        WRITE(LU,*) 'MPI ERROR ',IER
        CALL PLANTE(1)
        STOP
      ENDIF
#else
      WRITE(LU,*) 'CALL OF P_IWRIT IN ITS VOID VERSION'
#endif
!
!----------------------------------------------------------------------
!
      RETURN
      END
