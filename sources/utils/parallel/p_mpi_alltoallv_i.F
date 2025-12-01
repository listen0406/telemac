!> @brief CALLS FUNCTION MPI_ALLTOALLV FOR INTEGERS.
!!
!! @param[in]     SEND_BUFFER SEND BUFFER
!! @param[in]     NSEND       SPECIFIES THE NUMBER OF ELEMENTS TO SEND TO EACH
!!                            PROCESSOR
!! @param[in]     SEND_DISPL  DISPLACEMENT ARRAY FOR THE SEND BUFFER
!! @param[in]     SEND_DATYP  DATA TYPE OF SEND BUFFER ELEMENTS
!! @param[out]    RECV_BUFFER RECEIVE BUFFER
!! @param[in]     NRECV       SPECIFIES THE MAXIMUM NUMBER OF ELEMENTS THAT
!!                            CAN BE RECEIVED FROM EACH PROCESSOR
!! @param[in]     RECV_DISPL  DISPLACEMENT ARRAY FOR THE RECEIVE BUFFER
!! @param[in]     RECV_DATYP  DATA TYPE OF RECEIVE BUFFER ELEMENTS
!! @param[out]    IERR        ERROR VALUE
      SUBROUTINE P_MPI_ALLTOALLV_I
     &(SEND_BUFFER,NSEND,SEND_DISPL,SEND_DATYP,RECV_BUFFER,NRECV,
     & RECV_DISPL,RECV_DATYP,IERR)
!
      USE DECLARATIONS_PARALLEL
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)  :: SEND_BUFFER(*),NSEND(*),SEND_DISPL(*)
      INTEGER, INTENT(IN)  :: SEND_DATYP,NRECV(*),RECV_DISPL(*)
      INTEGER, INTENT(IN)  :: RECV_DATYP
      INTEGER, INTENT(OUT) :: RECV_BUFFER(*),IERR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
#if defined HAVE_MPI
      CALL MPI_ALLTOALLV(SEND_BUFFER,NSEND,SEND_DISPL,SEND_DATYP,
     &                   RECV_BUFFER,NRECV,RECV_DISPL,RECV_DATYP,
     &                   COMM,IERR)
!
      IF(IERR.NE.0) THEN
        WRITE(LU,*) 'P_MPI_ALLTOALLV_I:'
        WRITE(LU,*) 'MPI ERROR ',IERR
        CALL PLANTE(1)
        STOP
      ENDIF
#else
      IERR=0
      RECV_BUFFER(1)=0
      WRITE(LU,*) 'CALL OF P_MPI_ALLTOALLV_I VOID VERSION'
#endif
!
!-----------------------------------------------------------------------
!
      RETURN
      END
