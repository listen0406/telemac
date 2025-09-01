!> @brief CALLS FUNCTION MPI_ADDRESS.
!!
!! @param[in]     LOCATION ADDRESS OF LOCATION
!! @param[out]    ADDRESS  LOCATION IN CALLER MEMORY
!! @param[out]    IER      ERROR VALUE
      SUBROUTINE P_MPI_ADDRESS
     &(LOCATION,ADDRESS,IER)
!
      USE DECLARATIONS_PARALLEL
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)                    :: LOCATION
      INTEGER, INTENT(OUT)                   :: IER
      INTEGER(KIND=MY_ADDRESS_KIND), INTENT(OUT) :: ADDRESS
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
#if defined HAVE_MPI
      CALL MPI_GET_ADDRESS(LOCATION,ADDRESS,IER)
!
      IF(IER.NE.0) THEN
        WRITE(LU,*) 'P_MPI_ADDRESS:'
        WRITE(LU,*) 'MPI ERROR ',IER
        CALL PLANTE(1)
        STOP
      ENDIF
#else
      IER=0
      ADDRESS=0
      WRITE(LU,*) 'CALL OF P_MPI_ADDRESS VOID VERSION'
#endif
!
!----------------------------------------------------------------------
!
      RETURN
      END
