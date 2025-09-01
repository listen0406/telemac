!> @brief CALLS FUNCTION MPI_ADDRESS (HERE 1ST ARGUMENT
!!        DOUBLE PRECISION ARRAY).
!!
!! @param[in]     LOCATION ADDRESS OF LOCATION
!! @param[out]    ADDRESS  LOCATION IN CALLER MEMORY
!! @param[out]    IER      ERROR VALUE
      SUBROUTINE P_MPI_ADDRESS3
     &(LOCATION,ADDRESS,IER)
!
      USE DECLARATIONS_PARALLEL
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN)            :: LOCATION(*)
      INTEGER, INTENT(OUT)                    :: IER
      INTEGER (KIND=MY_ADDRESS_KIND), INTENT(OUT) :: ADDRESS
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
#if defined HAVE_MPI
!     TERMINATE ON MPI PARTS NOT HANDLED BY COMPAD
#  if defined COMPAD
      WRITE(LU,*) 'P_MPI_ADDRESS3: COMPAD MAYBE CRITICAL',
     &     'MPI OPERATION'
      WRITE(LU,*) '  PLEASE CONTACT JR @ ADJOINTWARE'
      CALL PLANTE(1)
      STOP
#  endif
      CALL MPI_GET_ADDRESS(LOCATION,ADDRESS,IER)
!
      IF(IER.NE.0) THEN
        WRITE(LU,*) 'P_MPI_ADDRESS3:'
        WRITE(LU,*) 'MPI ERROR ',IER
        CALL PLANTE(1)
        STOP
      ENDIF
#else
      IER=0
      ADDRESS=0
      WRITE(LU,*) 'CALL OF P_MPI_ADDRESS3 VOID VERSION'
#endif
!
!----------------------------------------------------------------------
!
      RETURN
      END
