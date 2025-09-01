!> @brief Returns the number of interface point
!!
!! @param[in]     FFORMAT FORMAT OF THE FILE
!! @param[in]     FID     FILE DESCRIPTOR
!! @param[out]    NPTIR   NUMBER OF INTERFACE POINT
!! @param[out]    IERR    0 IF NO ERROR DURING THE EXECUTION
      SUBROUTINE GET_MESH_NPTIR
     &(FFORMAT,FID,NPTIR,IERR)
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
      INTEGER,          INTENT(OUT) :: NPTIR
      INTEGER,          INTENT(OUT) :: IERR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      NPTIR = 0
      SELECT CASE (FFORMAT(1:7))
        CASE ('SERAFIN')
          CALL GET_MESH_NPTIR_SRF(FID, NPTIR, IERR)
        CASE ('MED    ')
          CALL GET_MESH_NPTIR_MED(FID, NPTIR, IERR)
        CASE ('CGNS   ')
          CALL GET_MESH_NPTIR_CGNS(FID, NPTIR, IERR)
        CASE DEFAULT
          IERR = HERMES_UNKNOWN_FILE_FORMAT_ERR
          WRITE(ERROR_MESSAGE,*)
     &        'GET_MESH_NPTIR: BAD FILE FORMAT: ',FFORMAT
          RETURN
      END SELECT
!
!-----------------------------------------------------------------------
!
      RETURN
      END
