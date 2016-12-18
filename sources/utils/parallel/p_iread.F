!                    ******************
                     SUBROUTINE P_IREAD
!                    ******************
!! COMPAD-DCO  BEGIN  JR2016
!!  We need the number of elements and their size separately
!!    in order to compute the right number of bytes in AD-mode.
     &(BUFFER,N,BYTES,SOURCE,ITAG,IREQ)
!! COMPAD-DCO  original code
!!     &(BUFFER,NBYTES,SOURCE,ITAG,IREQ)
!! COMPAD-DCO  END  JR2016
!
!
!***********************************************************************
! PARALLEL   V6P1                                   21/08/2010
!***********************************************************************
!
!brief
!
!history  PASCAL VEZOLLES (IBM)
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
!| IREQ           |-->| NUMERO DE REQUEST POUR MPI_IRECV
!| ITAG           |-->| MESSAGE TAG
!|  N             | -->| NOMBRE DE ELEMENTS A TRANSMETTRE                  !!COMPAD                 
!|                |    | NUMBER OF ELEMENTS / ANZAHL DER ELEMENTE          !!COMPAD
!|  BYTES         | -->| NOMBRE DE BYTES A ELEMTENT                        !!COMPAD
!|                |    | SIZE OF ELEMENTS IN BYTES / GR"OSSE DER ELEMENTE  !!COMPAD
!!COMPAD!| NBYTES         |-->| NOMBRE DE BYTES A TRANSMETTRE              !!original 
!!COMPAD!|                |   | LENGTH IN BYTES / LAENGE IN BYTES          !!original 
!| SOURCE         |-->| ORIGINE DES DONNEES
!|                |   | TID OF THE SENDER / KNOTEN-ID DES SENDER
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
      INTEGER, INTENT(IN) :: N,BYTES,SOURCE,ITAG,IREQ
!! COMPAD-DCO  original code
!!      INTEGER, INTENT(IN) :: NBYTES,SOURCE,ITAG,IREQ
!! COMPAD-DCO  END    JR2016 
!! COMPAD-DCO  BEGIN  JR2016 
!!   no default initialisation for user type components allowed
!!     for assumed SIZE arrays  with intent OUT
#ifdef COMPAD_DEFINIT_COMPONENT
      DOUBLE PRECISION, INTENT(INOUT) :: BUFFER(*)
#else
      DOUBLE PRECISION, INTENT(OUT) :: BUFFER(*)
#endif !! COMPAD_DEFINIT_COMPONENT
!! COMPAD-DCO  original code
!!      DOUBLE PRECISION, INTENT(OUT) :: BUFFER(*)
!! COMPAD-DCO  END    JR2016 
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
#if defined (HAVE_MPI)
      INTEGER IER
!
!-----------------------------------------------------------------------
!
!     RECEIVES DATA
!
!-----------------------------------------------------------------------
!
!! COMPAD-DCO-MPILOG  BEGIN  JR2016
      WRITE(LU,*) 'COMPAD  ::  p_iread.F (IN) ::', 
     &     'N',N, 'BYTES',BYTES
!! COMPAD-DCO-MPILOG  END  JR2016
!! COMPAD-DCO  BEGIN  JR2016
!!  We need the number of elements and their size separately
!!    in order to compute the right number of bytes in AD-mode.
#ifdef COMPAD
!      NBYTES = N * MPI_SIZEOF_COMPAD_TYPE( ier )
      CALL AMPI_IRECV(BUFFER,N,AMPI_TYPE,SOURCE,ITAG,
     &                COMM,IREQ,IER)
#else  COMPAD
      CALL MPI_IRECV(BUFFER,N*BYTES,MPI_BYTE,SOURCE,ITAG,
     &               COMM,IREQ,IER)
#endif COMPAD
!! COMPAD-DCO  original code
!!      CALL MPI_IRECV(BUFFER,NBYTES,MPI_BYTE,SOURCE,ITAG,
!!     &               COMM,IREQ,IER)
!! COMPAD-DCO  END  JR2016
!
      IF(IER.NE.0) THEN
        IF(LNG.EQ.1) WRITE(LU,*) 'P_IREAD: ERREUR IN MPI_IRECV'
        IF(LNG.EQ.2) WRITE(LU,*) 'P_IREAD: ERROR IN MPI_IRECV'
        WRITE(LU,*) 'MPI ERROR ',IER
        CALL PLANTE(1)
        STOP
      ENDIF
#else
      BUFFER(1) = 0.0
      IF(LNG.EQ.1) WRITE(LU,*) 'APPEL DE P_IREAD VERSION VIDE'
      IF(LNG.EQ.2) WRITE(LU,*) 'CALL OF P_IREAD IN ITS VOID VERSION'
#endif
!
!-----------------------------------------------------------------------
!
      RETURN
      END
