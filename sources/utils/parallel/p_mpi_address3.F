!                       *************************
                        SUBROUTINE P_MPI_ADDRESS3
!                       *************************
!
     &(LOCATION,ADDRESS,IER)
!
!***********************************************************************
! PARALLEL   V6P1                                   21/08/2010
!***********************************************************************
!
!brief    CALLS FUNCTION MPI_ADDRESS (HERE 1ST ARGUMENT
!+                DOUBLE PRECISION ARRAY).
!
!history  J.-M. HERVOUET (LNHE)
!+        19/08/2008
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
!| ADDRESS        |-->| LOCATION IN CALLER MEMORY
!| IER            |<--| ERROR VALUE
!| LOCATION       |<--| ADDRESS OF LOCATION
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
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN)            :: LOCATION(*)
      INTEGER, INTENT(OUT)                    :: IER
      INTEGER (P_MPI_ADDRESS_KIND), INTENT(OUT) :: ADDRESS
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
#if defined (HAVE_MPI)
!! COMPAD-DCO-MPILOG  BEGIN  JR2016
      WRITE(LU,*) 'COMPAD  ::  p_mpi_address3.F (IN) '
!! COMPAD-DCO-MPILOG  END  JR2016
!! COMPAD-DCO-MPICHECK  BEGIN  JR2016
!!  Terminate on MPI stuff not handled by COMPAD properly.
      WRITE(LU,*) 'P_MPI_ADDRESS3: COMPAD MAYBE CRITICAL',
     &     'MPI OPERATION'
      WRITE(LU,*) '  PLEASE CONTACT JR @ STCE' 
      CALL PLANTE(1)
      STOP
!! COMPAD-DCO-MPICHECK  END  JR2016
      CALL MPI_GET_ADDRESS(LOCATION,ADDRESS,IER)
!
      IF(IER.NE.0) THEN
        WRITE(LU,*) 'P_MPI_ADDRESS3:'
        WRITE(LU,*) 'MPI ERROR ',IER
        CALL PLANTE(1)
        STOP
      ENDIF
!! COMPAD-DCO-MPILOG  BEGIN  JR2016
      WRITE(LU,*) 'COMPAD  ::  p_mpi_address3.F (OUT) ', ADDRESS
!! COMPAD-DCO-MPILOG  END  JR2016
#else
      IER=0
      ADDRESS=0
      IF(LNG.EQ.1) WRITE(LU,*) 'APPEL DE P_MPI_ADDRESS3 VERSION VIDE'
      IF(LNG.EQ.2) WRITE(LU,*) 'CALL OF P_MPI_ADDRESS3 VOID VERSION'
#endif
!
!----------------------------------------------------------------------
!
      RETURN
      END
