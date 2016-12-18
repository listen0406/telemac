!                    ******************************
                     SUBROUTINE P_MPI_ALLTOALLV_OIL
!                    ******************************
!
     &(SEND_BUFFER,NSEND,SEND_DISPL,SEND_DATYP,RECV_BUFFER,NRECV,
     & RECV_DISPL,RECV_DATYP,IERR)
!
!***********************************************************************
! PARALLEL   V6P3                                  21/08/2010
!***********************************************************************
!
!brief    Calls function MPI_ALLTOALLV with type OIL_TYPE.
!
!history  J-M HERVOUET (EDF R&D, LNHE)
!+        27/06/2013
!+        V6P3
!+   First version, inpired from P_MPI_ALLTOALLV.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| SEND_BUFFER    |-->| SEND BUFFER
!| NSEND          |-->| SPECIFIES THE NUMBER OF ELEMENTS TO SEND TO EACH
!|                |   | PROCESSOR
!| SEND_DISPL     |-->| DISPLACEMENT ARRAY FOR THE SEND BUFFER
!| SEND_DATYP     |-->| DATA TYPE OF SEND BUFFER ELEMENTS
!| RECV_BUFFER    |<--| RECEIVE BUFFER
!| NRECV          |-->| SPECIFIES THE MAXIMUM NUMBER OF ELEMENTS THAT
!|                |   | CAN BE RECEIVED FROM EACH PROCESSOR
!| RECV_DISPL     |-->| DISPLACEMENT ARRAY FOR THE RECEIVE BUFFER
!| RECV_DATYP     |-->| DATA TYPE OF RECEIVE BUFFER ELEMENTS
!| COMM           |-->| COMMUNICATOR
!| IERR           |-->| ERROR VALUE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_PARALLEL
      USE DECLARATIONS_SPECIAL
!! COMPAD-DCO-USEMPIMOD  BEGIN  JR2016
!!   Allow the use of mpi module
#ifdef  HAVE_MPI_MOD
      USE MPI
#endif  HAVE_MPI_MOD
!! COMPAD-DCO-USEMPIMOD  END    JR2016 
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)  :: NSEND(*),SEND_DISPL(*),SEND_DATYP,NRECV(*)
      INTEGER, INTENT(IN)  :: RECV_DISPL(*),RECV_DATYP
      INTEGER, INTENT(OUT) :: IERR
      TYPE(OIL_TYPE), INTENT(IN)  :: SEND_BUFFER(*)
!! COMPAD-DCO  BEGIN  JR2016 
!!   no default initialisation for user type components allowed
!!     for assumed SIZE arrays  with intent OUT
#ifdef COMPAD_DEFINIT_COMPONENT
      TYPE(OIL_TYPE), INTENT(INOUT) :: RECV_BUFFER(*)
#else
      TYPE(OIL_TYPE), INTENT(OUT) :: RECV_BUFFER(*)
#endif !! COMPAD_DEFINIT_COMPONENT
!! COMPAD-DCO  original code
!!      TYPE(OIL_TYPE), INTENT(OUT) :: RECV_BUFFER(*)
!! COMPAD-DCO  END    JR2016 
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      RECV_BUFFER(1)%MYPID = 0
      IERR = 0
#if defined (HAVE_MPI)
!! COMPAD-DCO-MPILOG  BEGIN  JR2016
      WRITE(LU,*) 'COMPAD  ::  p_mpi_alltoallv_oil.F (IN)::', 
     &     'SEND_DATYP',SEND_DATYP, 'RECV_DATYP',RECV_DATYP
!! COMPAD-DCO-MPILOG  END  JR2016
!! COMPAD-DCO-MPICHECK  BEGIN  JR2016
!!  Terminate on MPI stuff not handled by COMPAD properly.
      WRITE(LU,*) 'P_MPI_ALLTOALLV_OIL: COMPAD CRITICAL MPI OPERATION' 
      WRITE(LU,*) '  PLEASE CONTACT JR @ STCE' 
      CALL PLANTE(1)
      STOP
!! COMPAD-DCO-MPICHECK  END  JR2016
      CALL MPI_ALLTOALLV(SEND_BUFFER,NSEND,SEND_DISPL,SEND_DATYP,
     &                   RECV_BUFFER,NRECV,RECV_DISPL,RECV_DATYP,
     &                   COMM,IERR)
!
      IF(IERR.NE.0) THEN
        WRITE(LU,*) 'P_MPI_ALLTOALLV_OIL:'
        WRITE(LU,*) 'MPI ERROR ',IERR
        CALL PLANTE(1)
        STOP
      ENDIF
#else
      IF(LNG.EQ.1) WRITE(LU,*) 'APPEL DE P_MPI_ALLTOALLV_OIL '//
     &                         'VERSION VIDE'
      IF(LNG.EQ.2) WRITE(LU,*) 'CALL OF P_MPI_ALLTOALLV_OIL IN '//
     &                         'ITS VOID VERSION'
#endif
!
!-----------------------------------------------------------------------
!
      RETURN
      END
