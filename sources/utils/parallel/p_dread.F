!> @brief RECEIVES DATA.
!!
!! @param[in,out] BUFFER   RECEIVE DATA BUFFER
!! @param[in]     N        NUMBER OF ELEMENTS TO RECEIVE
!! @param[in]     BYTES    SIZE OF AN ELEMENT IN BYTES
!! @param[in]     SOURCE   ID OF THE SOURCE
!! @param[in]     DATATYPE DATATYPE OF THE ELEMENTS
!!                         0 - STRING
!!                         1 - BYTE1
!!                         2 - INTEGER2
!!                         3 - INTEGER4
!!                         4 - REAL4
!!                         5 - COMPLEX8
!!                         6 - REAL8
!!                         7 - COMPLEX16
      SUBROUTINE P_DREAD
     &(BUFFER,N,BYTES,SOURCE,DATATYPE)
!
      USE DECLARATIONS_PARALLEL
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     DISTINGUISHING THE NUMBER OF ELEMENTS AND THEIR SIZE
      INTEGER, INTENT(IN) :: N, BYTES,SOURCE,DATATYPE
!     NO DEFAULT INITIALISATION FOR USER TYPE COMPONENTS ALLOWED
      DOUBLE PRECISION, INTENT(INOUT) :: BUFFER(*)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
#if defined HAVE_MPI
      INTEGER STATUS(MPI_STATUS_SIZE)
      INTEGER IER
!
!-----------------------------------------------------------------------
!
!     RECEIVES DATA
!
!     DISTINGUISHING THE NUMBER OF ELEMENTS AND THEIR SIZE
!     NBYTES = N * MPI_SIZEOF_COMPAD_TYPE( ier )
#  ifdef COMPAD
      CALL AMPI_RECV(BUFFER,N,AMPI_TYPE,SOURCE,4711,
     &              COMM,STATUS,IER)
#  else
      CALL MPI_RECV(BUFFER,N*BYTES,MPI_BYTE,SOURCE,4711,
     &              COMM,STATUS,IER)
#  endif
!
      IF(IER.NE.0) THEN
        WRITE(LU,*) 'P_DREAD: ERROR IN MPI_RECV'
        WRITE(LU,*) 'MPI ERROR ',IER
        CALL PLANTE(1)
        STOP
      ENDIF
#else
      BUFFER(1)=0.D0
      WRITE(LU,*) 'CALL OF P_DREAD IN ITS VOID VERSION'
#endif
!
!-----------------------------------------------------------------------
!
      RETURN
      END
