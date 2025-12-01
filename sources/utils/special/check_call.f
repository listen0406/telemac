!> @brief Check the value of ierr and if different from 0 calls plante
!!
!! @param[in]     IERR
!! @param[in]     CHFILE
      SUBROUTINE CHECK_CALL
     &(IERR, CHFILE)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE

      INTEGER,       INTENT(IN) :: IERR
      CHARACTER(LEN=*), INTENT(IN) :: CHFILE
!
      CHARACTER(LEN=200) WRITE_ERROR
      EXTERNAL WRITE_ERROR
!
!-----------------------------------------------------------------------
!
      IF(IERR.NE.0) THEN
        WRITE(LU,*) 'ERROR ',IERR,'DURING CALL OF ',CHFILE
        WRITE(LU,*) 'ERROR TEXT: ',WRITE_ERROR(IERR)
        WRITE(LU,*) TRIM(ERROR_MESSAGE)
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
      END SUBROUTINE CHECK_CALL
