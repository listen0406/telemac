!> @brief Returns the coordinates for the given dimension
!!
!! @param[in]     FFORMAT FORMAT OF THE FILE
!! @param[in]     FID     FILE DESCRIPTOR
!! @param[in]     JDIM    DIMENSION NUMBER
!! @param[in]     NDIM    NUMBER OF DIMENSION OF THE MESH
!! @param[in]     NPOIN   TOTAL NUMBER OF NODES
!! @param[in,out] COORD   LOCAL TO GLOBAL NUMBERING ARRAY
!! @param[out]    IERR    0 IF NO ERROR DURING THE EXECUTION
      SUBROUTINE GET_MESH_COORD
     &(FFORMAT,FID,JDIM,NDIM,NPOIN,COORD,IERR)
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
      INTEGER,          INTENT(IN)  :: FID, JDIM, NDIM, NPOIN
      DOUBLE PRECISION, INTENT(INOUT) :: COORD(NPOIN)
      INTEGER,          INTENT(OUT) :: IERR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      SELECT CASE (FFORMAT(1:7))
        CASE ('SERAFIN')
          CALL GET_MESH_COORD_SRF(FID, JDIM, NPOIN, COORD, IERR)
        CASE ('MED    ')
          CALL GET_MESH_COORD_MED(FID, JDIM, NDIM, NPOIN, COORD, IERR)
        CASE ('CGNS   ')
          CALL GET_MESH_COORD_CGNS(FID, JDIM, NPOIN, COORD, IERR)
        CASE DEFAULT
          IERR = HERMES_UNKNOWN_FILE_FORMAT_ERR
          WRITE(ERROR_MESSAGE,*)
     &      'GET_MESH_COORD: BAD FILE FORMAT: ',FFORMAT
          RETURN
      END SELECT
!
!-----------------------------------------------------------------------
!
      RETURN
      END
