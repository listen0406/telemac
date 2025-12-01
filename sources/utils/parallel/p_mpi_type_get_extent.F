!> @brief CALLS FUNCTION MPI_TYPE_GET_EXTENT.
!!
!! @param[in]     DATATYPE    DATATYPE
!! @param[in,out] LOWER_BOUND LOWER BOUND OF THE DATATYPE
!! @param[in,out] EXTENT      EXTENT OF THE DATATYPE
!! @param[out]    IERR        ERROR VALUE
      SUBROUTINE P_MPI_TYPE_GET_EXTENT
     &(DATATYPE,LOWER_BOUND,EXTENT,IERR)
!
      USE DECLARATIONS_PARALLEL
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER(KIND=MY_ADDRESS_KIND), INTENT(INOUT) :: LOWER_BOUND,EXTENT
      INTEGER, INTENT(IN)                          :: DATATYPE
      INTEGER, INTENT(OUT)                         :: IERR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IERR = 0
#if defined HAVE_MPI
      CALL MPI_TYPE_GET_EXTENT(DATATYPE,LOWER_BOUND,EXTENT,IERR)
!
      IF(IERR.NE.0) THEN
        WRITE(LU,*) 'P_MPI_TYPE_EXTENT:'
        WRITE(LU,*) 'MPI ERROR ',IERR
        CALL PLANTE(1)
        STOP
      ENDIF
      RETURN
#else
      WRITE(LU,*) 'CALL OF P_MPI_TYPE_GET_EXTENT IN '//
     &            'ITS VOID VERSION'
#endif
!
!-----------------------------------------------------------------------
!
      END
