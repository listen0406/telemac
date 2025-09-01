!> @brief Returns the number of layers
!!
!! @param[in]     FFORMAT FORMAT OF THE FILE
!! @param[in]     FID     FILE DESCRIPTOR
!! @param[out]    NPLAN   THE NUMBER OF LAYERS
!! @param[out]    IERR    0 IF NO ERROR DURING THE EXECUTION
      SUBROUTINE GET_MESH_NPLAN
     &(FFORMAT,FID,NPLAN,IERR)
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
      INTEGER,          INTENT(OUT) :: NPLAN
      INTEGER,          INTENT(OUT) :: IERR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      NPLAN = 0
      SELECT CASE (FFORMAT(1:7))
        CASE ('SERAFIN')
          CALL GET_MESH_NPLAN_SRF(FID, NPLAN, IERR)
        CASE ('MED    ')
          CALL GET_MESH_NPLAN_MED(FID, NPLAN, IERR)
        CASE ('CGNS   ')
          CALL GET_MESH_NPLAN_CGNS(FID, NPLAN, IERR)
        CASE DEFAULT
          IERR = HERMES_UNKNOWN_FILE_FORMAT_ERR
          WRITE(ERROR_MESSAGE,*)
     &        'GET_MESH_NPLAN: BAD FILE FORMAT: ',FFORMAT
          RETURN
      END SELECT
!
!-----------------------------------------------------------------------
!
      RETURN
      END
