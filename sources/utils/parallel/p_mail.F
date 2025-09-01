!> @brief PASSES A CHARACTER STRING (OF LENGTH NCAR)
!!        FROM THE MASTER TO THE SLAVES.
!!
!! @param[in,out] CHAINE CHARACTER STRING
!! @param[in]     NCAR   SIZE OF THE CHARACTER STRING
      SUBROUTINE P_MAIL
     &(CHAINE,NCAR)
!
      USE DECLARATIONS_PARALLEL
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)               :: NCAR
      CHARACTER(LEN=PATH_LEN), INTENT(INOUT) :: CHAINE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
#if defined HAVE_MPI
      INTEGER IER
!
!-----------------------------------------------------------------------
!
      CALL MPI_BCAST(CHAINE,NCAR,MPI_CHARACTER,0,COMM,IER)
!
      IF (IER.NE.0) THEN
        WRITE(LU,*) 'P_MAIL: PROBLEM IN MPI_BCAST'
        WRITE (LU,*) 'MPI ERROR ',IER
        CALL PLANTE(1)
        STOP
      ENDIF
#else
      WRITE(LU,*) 'CALL OF P_MAIL IN ITS VOID VERSION'
#endif
!
!-----------------------------------------------------------------------
!
      RETURN
      END
