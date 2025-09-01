!> @brief
!!
!! @param[in,out] BUFFER ZONE TAMPON POUR LES DONNEES
!!                       BUFFER / PUFFERFELD
!! @param[in]     N      NOMBRE DE ELEMENTS A TRANSMETTRE
!!                       NUMBER OF ELEMENTS / ANZAHL DER ELEMENTE
!! @param[in]     BYTES  NOMBRE DE BYTES A ELEMTENT
!!                       SIZE OF ELEMENTS IN BYTES / GR"OSSE DER ELEMENTE
!! @param[in]     SOURCE ORIGINE DES DONNEES
!!                       TID OF THE SENDER / KNOTEN-ID DES SENDER
!! @param[in]     ITAG   MESSAGE TAG
!! @param[in,out] IREQ   NUMERO DE REQUEST POUR MPI_IRECV
      SUBROUTINE P_IREAD
     &(BUFFER,N,BYTES,SOURCE,ITAG,IREQ)
!
      USE DECLARATIONS_PARALLEL
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     DISTINGUISHING THE NUMBER OF ELEMENTS AND THEIR SIZE
      INTEGER, INTENT(IN) :: N,BYTES,SOURCE,ITAG
      INTEGER, INTENT(INOUT) :: IREQ
!     NO DEFAULT INITIALISATION FOR USER TYPE COMPONENTS ALLOWED
      DOUBLE PRECISION, INTENT(INOUT) :: BUFFER(*)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
#if defined HAVE_MPI
      INTEGER IER
!
!-----------------------------------------------------------------------
!
!     RECEIVES DATA
!
!-----------------------------------------------------------------------
!

!      DISTINGUISHING THE NUMBER OF ELEMENTS AND THEIR SIZE
!      NBYTES = N * MPI_SIZEOF_COMPAD_TYPE( ier )
#  ifdef COMPAD
      CALL AMPI_IRECV(BUFFER,N,AMPI_TYPE,SOURCE,ITAG,
     &                COMM,IREQ,IER)
#  else
      CALL MPI_IRECV(BUFFER,N*BYTES,MPI_BYTE,SOURCE,ITAG,
     &                COMM,IREQ,IER)
#  endif
!
      IF(IER.NE.0) THEN
        WRITE(LU,*) 'P_IREAD: ERROR IN MPI_IRECV'
        WRITE(LU,*) 'MPI ERROR ',IER
        CALL PLANTE(1)
        STOP
      ENDIF
#else
      BUFFER(1) = 0.0
      WRITE(LU,*) 'CALL OF P_IREAD IN ITS VOID VERSION'
#endif
!
!-----------------------------------------------------------------------
!
      RETURN
      END
