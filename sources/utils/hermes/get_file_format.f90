!> @brief Returns file format (usefull only for SERAFIN/SERAFIND)
!!
!! @param[in]     FFORMAT      FORMAT OF THE FILE
!! @param[in]     FILE_ID      FILE DESCRIPTOR
!! @param[out]    REAL_FFORMAT REAL FORMAT OF THE FILE
!! @param[out]    IERR         0 IF NO ERROR DURING THE EXECUTION
      SUBROUTINE GET_FILE_FORMAT
     &(FFORMAT,FILE_ID,REAL_FFORMAT,IERR)
!
      USE UTILS_SERAFIN, ONLY : GET_FILE_FORMAT_SRF
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=8), INTENT(IN)    :: FFORMAT
      INTEGER,          INTENT(IN)    :: FILE_ID
      CHARACTER(LEN=8), INTENT(OUT)   :: REAL_FFORMAT
      INTEGER,          INTENT(OUT)   :: IERR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IERR = 0
      SELECT CASE (FFORMAT(1:7))
        CASE ('SERAFIN')
          CALL GET_FILE_FORMAT_SRF(FFORMAT,FILE_ID,REAL_FFORMAT,IERR)
        CASE ('MED    ')
          REAL_FFORMAT = FFORMAT
        CASE ('VTK    ')
          REAL_FFORMAT = FFORMAT
        CASE ('CGNS   ')
          REAL_FFORMAT = FFORMAT
        CASE DEFAULT
          IERR = HERMES_UNKNOWN_FILE_FORMAT_ERR
          WRITE(ERROR_MESSAGE,*) 'GET_FILE_FORMAT: BAD FILE FORMAT: ',
     &                           FFORMAT
          RETURN
      END SELECT
!
!-----------------------------------------------------------------------
!
      RETURN
      END

