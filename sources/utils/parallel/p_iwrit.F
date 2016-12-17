!                    ******************
                     SUBROUTINE P_IWRIT
!                    ******************
!
!! COMPAD-DCO  BEGIN  JR2016
!!  We need the number of elements and their size separately
!!    in order to compute the right number of bytes in AD-mode.
     &(BUFFER,N,BYTES,DEST,ITAG,IREQ)
!! COMPAD-DCO  original code
!!     &(BUFFER,NBYTES,DEST,ITAG,IREQ)
!! COMPAD-DCO  END  JR2016
!
!***********************************************************************
! PARALLEL   V6P1                                   21/08/2010
!***********************************************************************
!
!brief    EXCHANGES VALUES BETWEEN PROCESSORS.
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
!| DEST           |-->| DESTINATION DES DONNEES
!|                |   | TID OF THE DEST.  / KNOTEN-ID DES EMPFAENGERS
!| IREQ           |-->| NUMERO DE REQUEST POUR MPI_ISEND
!| ITAG           |-->| MESSAGE TAG
!|  N             | -->| NOMBRE DE ELEMENTS A TRANSMETTRE                  !!COMPAD                 
!|                |    | NUMBER OF ELEMENTS / ANZAHL DER ELEMENTE          !!COMPAD
!|  BYTES         | -->| NOMBRE DE BYTES A ELEMTENT                        !!COMPAD
!|                |    | SIZE OF ELEMENTS IN BYTES / GR"OSSE DER ELEMENTE  !!COMPAD
!!COMPAD!| NBYTES         |-->| NOMBRE DE BYTES A TRANSMETTRE              !!original 
!!COMPAD!|                |   | LENGTH IN BYTES / LAENGE IN BYTES          !!original 
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_PARALLEL
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!! COMPAD-DCO  BEGIN  JR2016
!!  We need the number of elements and their size separately
!!    in order to compute the right number of bytes in AD-mode.
      INTEGER, INTENT(IN)          :: N, BYTES,DEST,ITAG,IREQ
!! COMPAD-DCO  original code
!!      INTEGER, INTENT(IN)          :: NBYTES,DEST,ITAG,IREQ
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
	WRITE(LU,*) 'COMPAD  ::  p_iwrit.F (IN) :: ', 
     &     'N',N, 'BYTES',BYTES,'ITAG',ITAG 
!! COMPAD-DCO-MPILOG  END  JR2016
!! COMPAD-DCO-MPICHECK  BEGIN  JR2016
!!  Terminate on MPI stuff not handled by COMPAD properly.
      WRITE(LU,*) 'P_IWRIT: COMPAD MAYBE CRITICAL',
     &     'MPI OPERATION'
      WRITE(LU,*) '  PLEASE CONTACT JR @ STCE' 
      CALL PLANTE(1)
      STOP
!! COMPAD-DCO-MPICHECK  END  JR2016
!! COMPAD-DCO  BEGIN  JR2016
!!  We need the number of elements and their size separately
!!    in order to compute the right number of bytes in AD-mode.
#ifdef COMPAD
!      NBYTES = N * MPI_SIZEOF_COMPAD_TYPE( ier )
      CALL AMPI_ISEND(BUFFER,N,AMPI_TYPE,DEST,ITAG,
     &                COMM,IREQ,IER)
#else  COMPAD
      CALL MPI_ISEND(BUFFER,N*BYTES,MPI_BYTE,DEST,ITAG,
     &               COMM,IREQ,IER)
#endif COMPAD
!! COMPAD-DCO  original code
!!      CALL MPI_ISEND(BUFFER,NBYTES,MPI_BYTE,DEST,ITAG,
!!     &               COMM,IREQ,IER)
!! COMPAD-DCO  END  JR2016
!
      IF(IER.NE.0) THEN
        IF(LNG.EQ.1) WRITE(LU,*) 'P_IWRIT: ERREUR IN MPI_ISEND'
        IF(LNG.EQ.2) WRITE(LU,*) 'P_IWRIT: ERROR IN MPI_ISEND'
        WRITE(LU,*) 'MPI ERROR ',IER
        CALL PLANTE(1)
        STOP
      ENDIF
#else
      IF(LNG.EQ.1) WRITE(LU,*) 'APPEL DE P_IWRIT VERSION VIDE'
      IF(LNG.EQ.2) WRITE(LU,*) 'CALL OF P_IWRIT IN ITS VOID VERSION'
#endif
!
!----------------------------------------------------------------------
!
      RETURN
      END
