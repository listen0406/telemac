!> @brief Returns The value for each point of a given variable
!!        for a given time step
!!
!! @param[in]     FFORMAT   FORMAT OF THE FILE
!! @param[in]     FID
!! @param[in]     RECORD    TIME STEP TO READ IN THE FILE
!! @param[in]     VAR_NAME  VARIABLE FOR WHICH WE NEED THE VALUE
!! @param[in,out] RES_VALUE VALUE FOR EACH POINT AT TIME STEP RECORD
!!                          FOR THE VARIABLE VAR_NAME
!! @param[in]     N         SIZE OF RES_VALUE
!! @param[out]    IERR      0 IF NO ERROR DURING THE EXECUTION
      SUBROUTINE GET_DATA_VALUE
     &(FFORMAT,FID,RECORD,VAR_NAME,RES_VALUE,N,IERR)
!
      USE UTILS_SERAFIN
      USE UTILS_MED
      USE UTILS_CGNS
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=8),  INTENT(IN)    :: FFORMAT
      INTEGER,           INTENT(IN)    :: FID
      INTEGER,           INTENT(IN)    :: RECORD
      CHARACTER(LEN=16), INTENT(IN)    :: VAR_NAME
      INTEGER,           INTENT(IN)    :: N
      DOUBLE PRECISION,  INTENT(INOUT) :: RES_VALUE(N)
      INTEGER,           INTENT(OUT)   :: IERR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      SELECT CASE (FFORMAT(1:7))
        CASE ('SERAFIN')
          CALL GET_DATA_VALUE_SRF(FID,RECORD,VAR_NAME,
     &                                RES_VALUE,N,IERR)
        CASE ('MED    ')
          CALL GET_DATA_VALUE_MED(FID,RECORD,VAR_NAME,
     &      RES_VALUE,N,IERR)
        CASE ('CGNS   ')
          CALL GET_DATA_VALUE_CGNS(FID,RECORD,VAR_NAME,
     &      RES_VALUE,N,IERR)
        CASE DEFAULT
          IERR = HERMES_UNKNOWN_FILE_FORMAT_ERR
          WRITE(ERROR_MESSAGE,*)
     &       'GET_DATA_VALUE: BAD FILE FORMAT: ',FFORMAT
          RETURN
      END SELECT
!
!-----------------------------------------------------------------------
!
      RETURN
      END
