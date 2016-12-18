!                    ************************
                     SUBROUTINE P_WAIT_PARACO
!                    ************************
!
     &(IBUF,NB)
!
!***********************************************************************
! PARALLEL   V6P2                                   21/08/2010
!***********************************************************************
!
!brief    WAITS AT THE END OF PARACO.
!
!history  PASCAL VEZOLLE (IBM)
!+        23/06/2008
!+        V5P9
!+
!
!history  N.DURAND (HRW), S.E.BOURBAN (HRW)
!+        13/07/2010
!+        V6P0
!+   Translation of French comments within the FORTRAN sources into
!+   English comments
!
!history  N.DURAND (HRW), S.E.BOURBAN (HRW)
!+        21/08/2010
!+        V6P0
!+   Creation of DOXYGEN tags for automated documentation and
!+   cross-referencing of the FORTRAN sources
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| IBUF           |--->| ARRAY OF REQUESTS
!| NB             |--->| LISTS LENGTH
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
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
!! COMPAD-DCO  BEGIN  JR2016 
!! Argument of MPI call with wrong INTENT
      INTEGER,INTENT(INOUT) :: IBUF(*)
      INTEGER,INTENT(IN)    :: NB
!! COMPAD-DCO  original code
!!      INTEGER,INTENT(IN) :: IBUF(*),NB
!! COMPAD-DCO  END    JR2016 
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
#if defined (HAVE_MPI)
      INTEGER IER
!
!-----------------------------------------------------------------------
!
!! COMPAD-DCO-MPILOG  BEGIN  JR2016
      WRITE(LU,*) 'COMPAD  ::  p_wait_paraco.F ',NB
!! COMPAD-DCO-MPILOG  original code
!! COMPAD-DCO  END  JR2016
      IF(NB.GT.100) THEN
        WRITE(LU,*) 'WAIT_PARACO:'
        WRITE(LU,*) 'DIMENSION OF WAIT_REQ TOO SMALL'
        CALL PLANTE(1)
        STOP
      ENDIF
!
!! COMPAD-DCO  BEGIN  JR2016
#ifdef COMPAD
      CALL AMPI_WAITALL(NB,IBUF,WAIT_REQ_PARACO,IER)
#else  COMPAD
      CALL MPI_WAITALL(NB,IBUF,WAIT_REQ_PARACO,IER)
#endif COMPAD
!! COMPAD-DCO  original code
!!      CALL MPI_WAITALL(NB,IBUF,WAIT_REQ_PARACO,IER)
!! COMPAD-DCO  END  JR2016
!
      IF(IER.NE.0) THEN
        WRITE(LU,*) 'WAIT_PARACO:'
        WRITE(LU,*) 'MPI ERROR ',IER
        CALL PLANTE(1)
        STOP
      ENDIF
#else
      IF(LNG.EQ.1) WRITE(LU,*) 'APPEL DE P_WAIT_PARACO VERSION VIDE'
      IF(LNG.EQ.2) WRITE(LU,*) 'CALL OF P_WAIT_PARACO IN VOID VERSION'
#endif
!
!----------------------------------------------------------------------
!
      RETURN
      END
