!> @brief EXCHANGES VALUES BETWEEN PROCESSORS.
!!
!! @param[in,out] BUFFER   DATA BUFFER TO SEND
!! @param[in]     N        NUMBER OF ELEMENTS TO SEND
!! @param[in]     BYTES    SIZE OF AN ELEMENT IN BYTES
!! @param[in]     DEST     ID OF THE DESTINATION
!! @param[in]     DATATYPE DATATYPE OF THE ELEMENTS
!!                         0 - STRING
!!                         1 - BYTE1
!!                         2 - INTEGER2
!!                         3 - INTEGER4
!!                         4 - REAL4
!!                         5 - COMPLEX8
!!                         6 - REAL8
!!                         7 - COMPLEX16
      SUBROUTINE P_DWRIT
     &(BUFFER,N,BYTES,DEST,DATATYPE)
!
      USE DECLARATIONS_PARALLEL
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     DISTINGUISHING THE NUMBER OF ELEMENTS AND THEIR SIZE
      INTEGER, INTENT(IN)          :: N,BYTES,DEST,DATATYPE
!     NO DEFAULT INITIALISATION FOR USER TYPE COMPONENTS ALLOWED
      DOUBLE PRECISION, INTENT(INOUT) :: BUFFER(*)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
#if defined HAVE_MPI
      INTEGER IER
!
!-----------------------------------------------------------------------
!
!     DISTINGUISHING THE NUMBER OF ELEMENTS AND THEIR SIZE
!     NBYTES = N * MPI_SIZEOF_COMPAD_TYPE( ier )
#  ifdef COMPAD
      CALL AMPI_SEND(BUFFER,N,AMPI_TYPE,DEST,4711,COMM,IER)
#  else
      CALL MPI_SEND(BUFFER,N*BYTES,MPI_BYTE,DEST,4711,COMM,IER)
#  endif
!
      IF (IER.NE.0) THEN
        WRITE(LU,*) 'P_DWRITE: ERROR IN MPI_SEND'
        WRITE(LU,*) 'MPI ERROR ',IER
        CALL PLANTE(1)
        STOP
      ENDIF
      RETURN
#else
      WRITE(LU,*) 'CALL OF P_DWRIT IN ITS VOID VERSION'
#endif
!
!----------------------------------------------------------------------
!
      END
