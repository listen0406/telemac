!> @brief Set endianess for a file
!!
!! @param[in]     FFORMAT   FORMAT OF THE FILE
!! @param[in]     FID       FILE DESCRIPTOR
!! @param[in]     ENDIANESS ENDIANESS
!! @param[out]    IERR      0 IF NO ERROR DURING THE EXECUTION
      SUBROUTINE SET_ENDIANESS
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
      CHARACTER(LEN=13),INTENT(IN)  :: ENDIANESS
      INTEGER,          INTENT(OUT) :: IERR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      ENDIAN = ENDIANESS
!
!-----------------------------------------------------------------------
!
      RETURN
      END
