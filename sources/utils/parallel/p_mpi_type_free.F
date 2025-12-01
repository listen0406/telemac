!> @brief CALLS FUNCTION MPI_TYPE_FREE.
!!
!! @param[in,out] DATATYPE DATATYPE
!! @param[out]    IERR     ERROR VALUE
      SUBROUTINE P_MPI_TYPE_FREE
     &(DATATYPE,IERR)
!
      USE DECLARATIONS_PARALLEL
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(INOUT)  :: DATATYPE
      INTEGER, INTENT(OUT) :: IERR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IERR = 0
#if defined HAVE_MPI
      CALL MPI_TYPE_FREE(DATATYPE,IERR)
!
      IF(IERR.NE.0) THEN
        WRITE(LU,*) 'P_MPI_TYPE_FREE:'
        WRITE(LU,*) 'MPI ERROR ',IERR
        CALL PLANTE(1)
        STOP
      ENDIF
#else
      WRITE(LU,*) 'CALL OF P_MPI_TYPE_FREE VOID VERSION'
#endif
!
!-----------------------------------------------------------------------
!
      RETURN
      END
