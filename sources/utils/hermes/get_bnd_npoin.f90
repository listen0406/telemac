!> @brief Returns the number of boundary points
!!
!! @param[in]     FFORMAT       FORMAT OF THE FILE
!! @param[in]     FID           FILE DESCRIPTOR
!! @param[in]     TYPE_BND_ELEM TYPE OF THE BOUNDARY ELEMENTS
!! @param[out]    NPTFR         NUMBER OF BOUNDARY POINTS
!! @param[out]    IERR          0 IF NO ERROR DURING THE EXECUTION
      SUBROUTINE GET_BND_NPOIN
     &(FFORMAT,FID,TYPE_BND_ELEM,NPTFR,IERR)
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
      INTEGER,          INTENT(OUT) :: NPTFR
      INTEGER,          INTENT(OUT) :: IERR
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      NPTFR = 0
      IF(TYPE_BND_ELEM.EQ.TYPE_NULL) THEN
        IERR = 0
        RETURN
      ENDIF
!
      SELECT CASE (FFORMAT(1:7))
        CASE ('SERAFIN')
          CALL GET_BND_NPOIN_SRF(FID, TYPE_BND_ELEM, NPTFR,IERR)
        CASE ('MED    ')
          CALL GET_BND_NPOIN_MED(FID,TYPE_BND_ELEM,NPTFR,IERR)
        CASE ('CGNS   ')
          CALL GET_BND_NPOIN_CGNS(FID, TYPE_BND_ELEM, NPTFR,IERR)
        CASE DEFAULT
          IERR = HERMES_UNKNOWN_FILE_FORMAT_ERR
          WRITE(ERROR_MESSAGE,*)
     &        'GET_BND_NPOIN: BAD FILE FORMAT: ',FFORMAT
          RETURN
      END SELECT
!
!-----------------------------------------------------------------------
!
      RETURN
      END
