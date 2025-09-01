!> @brief
!!
!! @param[out]    BUFFER BUFFER IN INTEGER 8 BYTES
!! @param[in]     NVAL   NUMBER OF VALUES TO BE TRANSMITTED
!! @param[in]     SOURCE ORIGINE DES DONNEES
!!                       TID OF THE SENDER / KNOTEN-ID DES SENDER
!! @param[in]     ITAG   MESSAGE TAG
!! @param[in,out] IREQ   NUMERO DE REQUEST POUR MPI_IRECV
      SUBROUTINE P_IREADI8
     &(BUFFER,NVAL,SOURCE,ITAG,IREQ)
!
      USE DECLARATIONS_PARALLEL
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)  :: NVAL,SOURCE,ITAG
      INTEGER, INTENT(INOUT) :: IREQ
      INTEGER(KIND=K8), INTENT(OUT) :: BUFFER(NVAL)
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
!                                8: TO BE PARAMETERISED ????
      CALL MPI_IRECV(BUFFER,NVAL*8,MPI_BYTE,SOURCE,ITAG,
     &               COMM,IREQ,IER)
!
      IF(IER.NE.0) THEN
        WRITE(LU,*) 'P_IREADI8: ERROR IN MPI_IRECV'
        WRITE(LU,*) 'MPI ERROR ',IER
        CALL PLANTE(1)
        STOP
      ENDIF
#else
      BUFFER(1) = 0
      WRITE(LU,*) 'CALL OF P_IREADI8 IN ITS VOID VERSION'
#endif
!
!-----------------------------------------------------------------------
!
      RETURN
      END
