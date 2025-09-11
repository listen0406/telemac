!> @brief Returns the local to global numbering array
!!
!! @param[in]     FFORMAT FORMAT OF THE FILE
!! @param[in]     FID     FILE DESCRIPTOR
!! @param[in,out] KNOLG   LOCAL TO GLOBAL NUMBERING ARRAY
!! @param[in]     NPOIN   NUMBER OF NODES
!! @param[out]    IERR    0 IF NO ERROR DURING THE EXECUTION
      SUBROUTINE GET_MESH_L2G_NUMBERING
     &(FFORMAT,FID,KNOLG,NPOIN,IERR)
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
      INTEGER,          INTENT(IN)  :: NPOIN
      INTEGER,          INTENT(INOUT) :: KNOLG(NPOIN)
      INTEGER,          INTENT(OUT) :: IERR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      SELECT CASE (FFORMAT(1:7))
        CASE ('SERAFIN')
          CALL GET_MESH_L2G_NUMBERING_SRF(FID, KNOLG, NPOIN, IERR)
        CASE ('MED    ')
          CALL GET_MESH_L2G_NUMBERING_MED(FID, KNOLG, NPOIN, IERR)
        CASE ('CGNS   ')
          CALL GET_MESH_L2G_NUMBERING_CGNS(FID, KNOLG, NPOIN, IERR)
        CASE DEFAULT
          IERR = HERMES_UNKNOWN_FILE_FORMAT_ERR
          WRITE(ERROR_MESSAGE,*)
     &       'GET_MESH_L2G_NUMBERING: BAD FILE FORMAT: ', FFORMAT
          RETURN
      END SELECT
!
!-----------------------------------------------------------------------
!
      RETURN
      END
