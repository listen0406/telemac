!> @brief Reads the number of boundary elements
!!
!! @param[in]     FFORMAT       FORMAT OF THE FILE
!! @param[in]     FID           FILE DESCRIPTOR
!! @param[in]     TYPE_BND_ELEM TYPE OF THE BOUNDARY ELEMENTS
!! @param[out]    NELEM         NUMBER OF BOUNDARY ELEMENTS
!! @param[out]    IERR          0 IF NO ERROR DURING THE EXECUTION
      SUBROUTINE GET_BND_NELEM
     &(FFORMAT,FID,TYPE_BND_ELEM,NELEM,IERR)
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
      INTEGER,          INTENT(IN)  :: TYPE_BND_ELEM
      INTEGER,          INTENT(OUT) :: NELEM
      INTEGER,          INTENT(OUT) :: IERR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      NELEM = 0
      IF(TYPE_BND_ELEM.EQ.TYPE_NULL) THEN
        RETURN
      ENDIF
!
      SELECT CASE (FFORMAT(1:7))
        CASE ('SERAFIN')
          CALL GET_BND_NELEM_SRF(FID, TYPE_BND_ELEM, NELEM, IERR)
        CASE ('MED    ')
          CALL GET_BND_NELEM_MED(FID, TYPE_BND_ELEM, NELEM, IERR)
        CASE ('CGNS   ')
          CALL GET_BND_NELEM_CGNS(FID, TYPE_BND_ELEM, NELEM, IERR)
        CASE DEFAULT
          IERR = HERMES_UNKNOWN_FILE_FORMAT_ERR
          WRITE(ERROR_MESSAGE,*)
     &      'GET_BND_NELEM: BAD FILE FORMAT: ',FFORMAT
          RETURN
      END SELECT
!
!-----------------------------------------------------------------------
!
      RETURN
      END
