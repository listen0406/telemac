!                    ***********************************
                     SUBROUTINE P_MPI_TYPE_CREATE_STRUCT
!                    ***********************************
!
     &(NBLOCK,NELEM,DISPL,ELEM_TYPE,NEW_DATATYPE,IERR)
!
!***********************************************************************
! PARALLEL   V6P2                                   21/08/2010
!***********************************************************************
!
!brief    CALLS FUNCTION MPI_TYPE_STRUCT.
!
!history  C. DENIS (SINETICS)
!+        27/10/2009
!+        V6P0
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
!| NBLOCK           |-->| NUMBER OF BLOCKS
!| NELEM            |-->| NUMBER OF ELEMENTS IN EACH BLOCK
!| DISPL            |-->| BYTE DISLACEMENT   IN EACH BLOCK
!| ELEM_TYPE        |-->| TYPE OF ELEMENTS   IN EACH BLOCK
!| NEW_DATATYPE     |<--| NEW DATATYPE
!| IERR             |<--| ERROR VALUE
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
!#if defined (HAVE_MPI)
!      include "mpif.h"
!#endif
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)                           :: NBLOCK
      INTEGER, INTENT(OUT)                          :: IERR
      INTEGER, INTENT(OUT)                          :: NEW_DATATYPE
      INTEGER, INTENT(IN)                           :: NELEM(NBLOCK)
      INTEGER, INTENT(IN)                           :: ELEM_TYPE(NBLOCK)
      INTEGER(KIND=P_MPI_ADDRESS_KIND), INTENT(INOUT) :: DISPL(NBLOCK)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IERR = 0
      NEW_DATATYPE = 0
#if defined (HAVE_MPI)
!! COMPAD-DCO-MPILOG  BEGIN  JR2016
      WRITE(LU,*) 'COMPAD  ::  p_mpi_type_create_struct.F (IN) ',
     &  'NBLOCK ', NBLOCK, 'ELEM_TYPE',ELEM_TYPE
!! COMPAD-DCO-MPILOG  END  JR2016
      CALL MPI_TYPE_CREATE_STRUCT(NBLOCK,NELEM,DISPL,ELEM_TYPE,
     &                            NEW_DATATYPE,IERR)
!
      IF(IERR.NE.0) THEN
        WRITE(LU,*) 'P_MPI_TYPE_STRUCT:'
        WRITE(LU,*) 'MPI ERROR ',IERR
        CALL PLANTE(1)
        STOP
      ENDIF
!! COMPAD-DCO-MPILOG  BEGIN  JR2016
      WRITE(LU,*) 'COMPAD  ::  p_mpi_type_create_struct.F (OUT)',
     &  'NBLOCK ',NBLOCK, 'ELEM_TYPE',ELEM_TYPE,
     &  'NEW_DATATYPE',NEW_DATATYPE
!! COMPAD-DCO-MPILOG  END  JR2016
      RETURN
#else
      IF(LNG.EQ.1) WRITE(LU,*) 'APPEL DE P_MPI_TYPE_CREATE_STRUCT '//
     &                         'VERSION VIDE'
      IF(LNG.EQ.2) WRITE(LU,*) 'CALL OF P_MPI_TYPE_CREATE_STRUCT IN '//
     &                         'ITS VOID VERSION'
#endif
!
!-----------------------------------------------------------------------
!
      END
