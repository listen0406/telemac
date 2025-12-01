!> @brief Calls function MPI_ALLTOALLV with type ALG_TYPE.
!!
!! @param[in]     SEND_BUFFER SEND BUFFER
!! @param[in]     NSEND       SPECIFIES THE NUMBER OF ELEMENTS TO SEND TO EACH
!!                            PROCESSOR
!! @param[in]     SEND_DISPL  DISPLACEMENT ARRAY FOR THE SEND BUFFER
!! @param[in]     SEND_DATYP  DATA TYPE OF SEND BUFFER ELEMENTS
!! @param[in,out] RECV_BUFFER RECEIVE BUFFER
!! @param[in]     NRECV       SPECIFIES THE MAXIMUM NUMBER OF ELEMENTS THAT
!!                            CAN BE RECEIVED FROM EACH PROCESSOR
!! @param[in]     RECV_DISPL  DISPLACEMENT ARRAY FOR THE RECEIVE BUFFER
!! @param[in]     RECV_DATYP  DATA TYPE OF RECEIVE BUFFER ELEMENTS
!! @param[out]    IERR        ERROR VALUE
      SUBROUTINE P_MPI_ALLTOALLV_ALG
     &(SEND_BUFFER,NSEND,SEND_DISPL,SEND_DATYP,RECV_BUFFER,NRECV,
     & RECV_DISPL,RECV_DATYP,IERR)
!
      USE DECLARATIONS_PARALLEL
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)  :: NSEND(*),SEND_DISPL(*),SEND_DATYP,NRECV(*)
      INTEGER, INTENT(IN)  :: RECV_DISPL(*),RECV_DATYP
      INTEGER, INTENT(OUT) :: IERR
      TYPE(ALG_TYPE), INTENT(IN)  :: SEND_BUFFER(*)
!     NO DEFAULT INITIALISATION FOR USER TYPE COMPONENTS ALLOWED
      TYPE(ALG_TYPE), INTENT(INOUT) :: RECV_BUFFER(*)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      RECV_BUFFER(1)%MYPID = 0
      IERR = 0
!
#if defined HAVE_MPI
!     TERMINATE ON MPI PARTS NOT HANDLED BY COMPAD
#  if defined COMPAD
      WRITE(LU,*) 'P_MPI_ALLTOALLV_ALG: COMPAD CRITICAL MPI OPERATION'
      WRITE(LU,*) '  PLEASE CONTACT JR @ ADJOINTWARE'
      CALL PLANTE(1)
      STOP
#  endif
      CALL MPI_ALLTOALLV(SEND_BUFFER,NSEND,SEND_DISPL,SEND_DATYP,
     &                   RECV_BUFFER,NRECV,RECV_DISPL,RECV_DATYP,
     &                   COMM,IERR)
!
      IF(IERR.NE.0) THEN
        WRITE(LU,*) 'P_MPI_ALLTOALLV_ALG:'
        WRITE(LU,*) 'MPI ERROR ',IERR
        CALL PLANTE(1)
        STOP
      ENDIF
      RETURN
#else
      WRITE(LU,*) 'CALL OF P_MPI_ALLTOALLV_ALG IN '//
     &                         'ITS VOID VERSION'
#endif
!
!-----------------------------------------------------------------------
!
      END
