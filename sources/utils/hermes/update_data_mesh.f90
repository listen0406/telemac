!> @brief Update mesh coordinates
!!
!! @param[in]     FFORMAT     Format of the file
!! @param[in]     FILE_ID     File descriptor
!! @param[in]     TIME        Time of the data
!! @param[in]     RECORD      Time step of the data
!! @param[in]     NB_DIM_MESH Dimension of the mesh
!! @param[in]     NPOIN       Number of points in the mesh
!! @param[in]     COORD       Coordinates table
!! @param[out]    IERR        0 if no error during the opening
      SUBROUTINE UPDATE_DATA_MESH
     &(FFORMAT,FILE_ID,TIME,RECORD,NB_DIM_MESH,NPOIN,COORD,IERR)
!
      USE UTILS_MED
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=8), INTENT(IN)  :: FFORMAT
      INTEGER,          INTENT(IN)  :: FILE_ID
      DOUBLE PRECISION, INTENT(IN)  :: TIME
      INTEGER,          INTENT(IN)  :: RECORD
      INTEGER,          INTENT(IN)  :: NB_DIM_MESH, NPOIN
      DOUBLE PRECISION, INTENT(IN)  :: COORD(NB_DIM_MESH*NPOIN)
      INTEGER,          INTENT(OUT) :: IERR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IERR=0
      SELECT CASE (FFORMAT(1:7))
        CASE ('SERAFIN')
          WRITE(LU,*)'NO NEED TO UPDATE MESH COORDINATES FOR SLF FORMAT'
        CASE ('MED    ')
! Do nothing for now as the option is not available in Paravis
          RETURN
          CALL UPDATE_DATA_MESH_MED (FILE_ID,TIME,RECORD,NB_DIM_MESH,
     &                               NPOIN,COORD,IERR)
        CASE DEFAULT
          IERR = HERMES_UNKNOWN_FILE_FORMAT_ERR
          WRITE(ERROR_MESSAGE,*) 'ADD_DATA: BAD FILE FORMAT: ',FFORMAT
          RETURN
      END SELECT
!
!-----------------------------------------------------------------------
!
      RETURN
      END
