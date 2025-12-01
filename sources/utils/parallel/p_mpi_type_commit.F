!> @brief CALLS FUNCTION MPI_TYPE_COMMIT.
!!
!! @param[in,out] DATA_TYPE DATATYPE
!! @param[out]    IERR      ERROR VALUE
      SUBROUTINE P_MPI_TYPE_COMMIT
     &(DATA_TYPE,IERR)
!
      USE DECLARATIONS_PARALLEL
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(INOUT)  :: DATA_TYPE
      INTEGER, INTENT(OUT) :: IERR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IERR = 0
#if defined HAVE_MPI
      CALL MPI_TYPE_COMMIT(DATA_TYPE,IERR)
!
      IF(IERR.NE.0) THEN
        WRITE(LU,*) 'P_MPI_TYPE_COMMIT:'
        WRITE(LU,*) 'MPI ERROR ',IERR
        CALL PLANTE(1)
        STOP
      ENDIF
      RETURN
#else
      IERR = 0
      WRITE(LU,*) 'CALL OF P_MPI_TYPE_COMMIT VOID VERSION'
#endif
!
!-----------------------------------------------------------------------
!
      END
