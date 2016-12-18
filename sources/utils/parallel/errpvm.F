!                    *****************
                     SUBROUTINE ERRPVM
!                    *****************
!
     &(ERROR_NUMBER)
!
!***********************************************************************
! PARALLEL   V6P2                                   21/08/2010
!***********************************************************************
!
!brief    WRITES OUT THE ERROR MESSAGES FOR PVM.
!
!history  RAINER JOHANNI (SGI MUNICH)
!+        **/10/1999
!+
!+   ADAPTED FOR MPI
!
!history  J.A. JANKOWSKI (BAW KARLSRUHE)
!+        28/12/1999
!+
!+   RELEASE 5.0 MODIFIED
!
!history  J-M HERVOUET (LNHE)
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
!| ERROR_NUMBER   |-->| ERROR RETURN VALUE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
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
      INTEGER, INTENT(IN) :: ERROR_NUMBER
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
#if defined (HAVE_MPI)
!! COMPAD-DCO-MPILOG  BEGIN  JR2016
      WRITE(LU,*) 'COMPAD  ::  errpvm.F  (IN) :: ERROR_NUMBER',
     &     ERROR_NUMBER
!! COMPAD-DCO-MPILOG  END  JR2016
      WRITE(LU,*) 'MPI ERROR NUMBER: ',ERROR_NUMBER
      WRITE(LU,*) 'MPI ERROR NUMBER: ',ERROR_NUMBER
!
#else
      IF(LNG.EQ.1) WRITE(LU,*) 'APPEL DE ERRPVM VERSION VIDE'
      IF(LNG.EQ.2) WRITE(LU,*) 'CALL OF ERRPVM IN ITS VOID VERSION'
!
#endif
      RETURN
      END
