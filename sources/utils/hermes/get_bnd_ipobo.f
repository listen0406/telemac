!> @brief Returns an array containing
!!        1 if a point is a boundary point 0 otherwise
!!
!! @param[in]     FFORMAT      FORMAT OF THE FILE
!! @param[in]     FID          FILE DESCRIPTOR
!! @param[in]     NPOIN        TOTAL NUMBER OF NODES
!! @param[in]     NELEBD       TOTAL NUMBER OF BOUNDARY ELEMENTS
!! @param[in]     TYP_BND_ELEM TYPE OF THE BOUNDARY ELEMENT
!! @param[in,out] IPOBO        AN ARRAY CONTAINING
!!                             1 IF A POINT IS A BOUNDARY POINT 0 OTHERWISE
!! @param[out]    IERR         0 IF NO ERROR DURING THE EXECUTION
      SUBROUTINE GET_BND_IPOBO
     &(FFORMAT,FID,NPOIN,NELEBD,TYP_BND_ELEM,IPOBO,IERR)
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
      INTEGER,          INTENT(IN)  :: FID, NPOIN, TYP_BND_ELEM
      INTEGER,          INTENT(IN)  :: NELEBD
      INTEGER,          INTENT(INOUT) :: IPOBO(NPOIN)
      INTEGER,          INTENT(OUT) :: IERR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IF((TYP_BND_ELEM.EQ.TYPE_NULL).OR.(NELEBD.EQ.0)) THEN
        IPOBO(:) = 0
        RETURN
      ENDIF
!
      SELECT CASE (FFORMAT(1:7))
        CASE ('SERAFIN')
          CALL GET_BND_IPOBO_SRF(FID, NPOIN,IPOBO, IERR)
        CASE ('MED    ')
          CALL GET_BND_IPOBO_MED(FID,TYP_BND_ELEM,NPOIN,IPOBO,IERR)
        CASE ('CGNS   ')
          CALL GET_BND_IPOBO_CGNS(FID, TYP_BND_ELEM,NPOIN,IPOBO, IERR)
        CASE DEFAULT
          IERR = HERMES_UNKNOWN_FILE_FORMAT_ERR
          WRITE(ERROR_MESSAGE,*)
     &        'GET_BND_IPOBO: BAD FILE FORMAT: ',FFORMAT
          RETURN
      END SELECT
!
!-----------------------------------------------------------------------
!
      RETURN
      END
