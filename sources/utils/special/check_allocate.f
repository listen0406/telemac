!> @brief GIVES THE EXTENSION FOR NAMING FILES IN PARALLEL
!!
!! @param[in]     IERR
!! @param[in]     CHFILE
      SUBROUTINE CHECK_ALLOCATE
     &(IERR, CHFILE)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE

      INTEGER,       INTENT(IN) :: IERR
      CHARACTER(LEN=*), INTENT(IN) :: CHFILE
!
!-----------------------------------------------------------------------
!
      IF(IERR.NE.0) THEN
        WRITE(LU,*) 'ERREUR LORS DE L ALLOCATION DE ',CHFILE
        CALL PLANTE(1)
      ENDIF
!
!-----------------------------------------------------------------------
!
      END SUBROUTINE CHECK_ALLOCATE
