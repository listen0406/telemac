!> @brief REDUCTION OF A VECTOR OF LOGICALS WITH DIFFUSION OF
!!        THE RESULT TO ALL THE PROCESSORS.
!!
!! @param[in]     BUFFER_LENGTH BUFFER SIZE
!! @param[in,out] LBUFFER       SEND BUFFER
      SUBROUTINE P_LSUM
     &(BUFFER_LENGTH,LBUFFER)
!
      USE DECLARATIONS_PARALLEL
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: BUFFER_LENGTH
      LOGICAL, DIMENSION(BUFFER_LENGTH), INTENT(INOUT) :: LBUFFER
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
#if defined HAVE_MPI
      LOGICAL, DIMENSION(:), ALLOCATABLE :: LAUX
      INTEGER IER,I
!
!-----------------------------------------------------------------------
!
      ALLOCATE(LAUX(BUFFER_LENGTH),STAT=IER)
      CALL CHECK_ALLOCATE(IER, 'LAUX')
!
      DO I=1,BUFFER_LENGTH
        LAUX(I)=LBUFFER(I)
      ENDDO
!
      CALL MPI_ALLREDUCE(LAUX,LBUFFER,BUFFER_LENGTH,MPI_LOGICAL,
     &                   MPI_LOR,COMM,IER)
!
      IF(IER.NE.0) THEN
        WRITE(LU,*) 'P_LSUM: ERROR IN MPI_ALLREDUCE'
        WRITE(LU,*) 'MPI ERROR: ',IER
!       CALL PLANTE(1)
        STOP
      ENDIF
!
      DEALLOCATE(LAUX)
#else
      WRITE(LU,*) 'CALL OF P_LSUM IN ITS VOID VERSION'
!
      LBUFFER = .FALSE.
!
#endif
!
!-----------------------------------------------------------------------
!
      RETURN
      END
