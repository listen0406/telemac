!> @brief Returns endianess of a file
!!
!! @param[in]     FFORMAT   FORMAT OF THE FILE
!! @param[in]     FID       FILE DESCRIPTOR
!! @param[out]    ENDIANESS ENDIANESS
!! @param[out]    IERR      0 IF NO ERROR DURING THE EXECUTION
      SUBROUTINE GET_ENDIANESS
     &(FFORMAT,FID,ENDIANESS,IERR)
!
      USE UTILS_SERAFIN
      USE UTILS_MED
      USE UTILS_CGNS
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=8), INTENT(IN)  :: FFORMAT
      INTEGER,          INTENT(IN)  :: FID
      CHARACTER(LEN=13),INTENT(OUT) :: ENDIANESS
      INTEGER,          INTENT(OUT) :: IERR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      SELECT CASE (FFORMAT(1:7))
        CASE ('SERAFIN')
          CALL GET_ENDIANESS_SRF(FID, ENDIANESS, IERR)
        CASE ('MED    ')
          ENDIANESS = ENDIAN
        CASE DEFAULT
          IERR = HERMES_UNKNOWN_FILE_FORMAT_ERR
          WRITE(ERROR_MESSAGE,*)
     &          'GET_ENDIANESS: BAD FILE FORMAT: ',FFORMAT
          RETURN
      END SELECT
!
!-----------------------------------------------------------------------
!
      RETURN
      END
