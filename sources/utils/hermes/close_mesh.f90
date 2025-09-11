!> @brief CLOSES A MESH FILE
!!
!! @param[in]     FFORMAT     FORMAT OF THE FILE
!! @param[in]     FILE_ID     FILE DESCRIPTOR
!! @param[out]    IERR        0 IF NO ERROR DURING THE EXECUTION
!! @param[in]     MESH_NUMBER IF PRESENT, THIS IS THE NUMBER OF THE PART OF
!!                            THE CONCATENATED FILE WE WANT TO ACCESS
      SUBROUTINE CLOSE_MESH
     &(FFORMAT,FILE_ID,IERR,MESH_NUMBER)
!
      USE UTILS_SERAFIN, ONLY : CLOSE_MESH_SRF
      USE UTILS_MED, ONLY : CLOSE_MESH_MED
      USE UTILS_VTK, ONLY : CLOSE_MESH_VTK
      USE UTILS_CGNS, ONLY : CLOSE_MESH_CGNS
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=8),  INTENT(IN)  :: FFORMAT
      INTEGER,           INTENT(IN)  :: FILE_ID
      INTEGER,           INTENT(OUT) :: IERR
      INTEGER, OPTIONAL, INTENT(IN)  :: MESH_NUMBER
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      SELECT CASE (FFORMAT(1:7))
        CASE ('SERAFIN')
          CALL CLOSE_MESH_SRF(FILE_ID,IERR,MESH_NUMBER)
        CASE ('MED    ')
          CALL CLOSE_MESH_MED(FILE_ID,IERR)
        CASE ('VTK    ')
          CALL CLOSE_MESH_VTK(FILE_ID,IERR)
        CASE ('CGNS   ')
          CALL CLOSE_MESH_CGNS(FILE_ID,IERR)
        CASE DEFAULT
          IERR = HERMES_UNKNOWN_FILE_FORMAT_ERR
          WRITE(ERROR_MESSAGE,*) 'CLOSE_MESH: BAD FILE FORMAT: ',FFORMAT
          RETURN
      END SELECT
!
!-----------------------------------------------------------------------
!
      RETURN
      END

