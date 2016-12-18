!                    *****************
                     SUBROUTINE P_WRIT
!                    *****************
!
!! COMPAD-DCO  BEGIN  JR2016
!!  We need the number of elements and their size separately
!!    in order to compute the right number of bytes in AD-mode.
     &(BUFFER,N,BYTES,DEST,DATATYPE)
!! COMPAD-DCO  original code
!!     &(BUFFER,NBYTES,DEST,DATATYPE)
!! COMPAD-DCO  END  JR2016
!
!***********************************************************************
! PARALLEL   V6P1                                   21/08/2010
!***********************************************************************
!
!brief    EXCHANGES VALUES BETWEEN PROCESSORS.
!
!history  REINHARD HINKELMANN (HANOVER)
!+        08/06/1996
!+
!+   MODIFIED
!
!history  J-M HERVOUET (LNH)
!+        17/12/1996
!+
!+   MODIFIED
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
!history  HANS HERRMANN (HANOVRE)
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
!| BUFFER         |-->| ZONE TAMPON POUR LES DONNEES
!|                |   | BUFFER / PUFFERFELD
!| DEST           |-->| DESTINATION DES DONNEES
!|                |   | TID OF THE DEST.  / KNOTEN-ID DES EMPFAENGERS
!|  N             | -->| NOMBRE DE ELEMENTS A TRANSMETTRE                  !!COMPAD                 
!|                |    | NUMBER OF ELEMENTS / ANZAHL DER ELEMENTE          !!COMPAD
!|  BYTES         | -->| NOMBRE DE BYTES A ELEMTENT                        !!COMPAD
!|                |    | SIZE OF ELEMENTS IN BYTES / GR"OSSE DER ELEMENTE  !!COMPAD
!!COMPAD!| NBYTES         |-->| NOMBRE DE BYTES A TRANSMETTRE              !!original 
!!COMPAD!|                |   | LENGTH IN BYTES / LAENGE IN BYTES          !!original 
!| DATATYPE       |-->| TYPE DES DONNEES (MSGTAG DE PVM)
!|                |   | 0 - STRING
!|                |   | 1 - BYTE1
!|                |   | 2 - INTEGER2
!|                |   | 3 - INTEGER4
!|                |   | 4 - REAL4
!|                |   | 5 - COMPLEX8
!|                |   | 6 - REAL8
!|                |   | 7 - COMPLEX16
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
!!  We need the number of elements and their size separately
!!    in order to compute the right number of bytes in AD-mode.
      INTEGER, INTENT(IN)          :: N,BYTES,DEST,DATATYPE
!! COMPAD-DCO  original code
!!        INTEGER, INTENT(IN)          :: NBYTES,DEST,DATATYPE
!! COMPAD-DCO  END  JR2016
      DOUBLE PRECISION, INTENT(IN) :: BUFFER(*)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
#if defined (HAVE_MPI)
      INTEGER IER
!
!-----------------------------------------------------------------------
!
!! COMPAD-DCO-MPILOG  BEGIN  JR2016
      WRITE(LU,*) 'COMPAD  ::  p_writ.F (IN) :: DATATYPE', DATATYPE
!! COMPAD-DCO-MPILOG  END  JR2016
!! COMPAD-DCO  BEGIN  JR2016
!!  We need the number of elements and their size separately
!!    in order to compute the right number of bytes in AD-mode.
#ifdef COMPAD
!      NBYTES = N * MPI_SIZEOF_COMPAD_TYPE( ier )
      CALL AMPI_SEND(BUFFER,N,AMPI_TYPE,DEST,4711,COMM,IER)
#else COMPAD
      CALL MPI_SEND(BUFFER,N*BYTES,MPI_BYTE,DEST,4711,COMM,IER)
#endif COMPAD
!! COMPAD-DCO  original code
!!      CALL MPI_SEND(BUFFER,NBYTES,MPI_BYTE,DEST,4711,COMM,IER)
!! COMPAD-DCO  END  JR2016
!
      IF (IER.NE.0) THEN
        IF(LNG.EQ.1) WRITE(LU,*) 'P_WRITE: ERREUR IN MPI_SEND'
        IF(LNG.EQ.2) WRITE(LU,*) 'P_WRITE: ERROR IN MPI_SEND'
        WRITE(LU,*) 'MPI ERROR ',IER
        CALL PLANTE(1)
        STOP
      ENDIF
      RETURN
#else
      IF(LNG.EQ.1) WRITE(LU,*) 'APPEL DE P_WRIT VERSION VIDE'
      IF(LNG.EQ.2) WRITE(LU,*) 'CALL OF P_WRIT IN ITS VOID VERSION'
#endif
!
!----------------------------------------------------------------------
!
      END
