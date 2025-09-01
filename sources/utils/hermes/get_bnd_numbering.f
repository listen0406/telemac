!> @brief Returns an array containing
!!        The association of boundary numbering to mesh numbering
!!
!! @param[in]     FFORMAT      FORMAT OF THE FILE
!! @param[in]     FID          FILE DESCRIPTOR
!! @param[in]     TYP_BND_ELEM TYPE OF THE BOUNDARY ELEMENT
!! @param[in]     NPTFR        NUMBER OF BOUNDARY POINTS
!! @param[in,out] NBOR         AN ARRAY CONTAINING THE NUMBERING IN THE MESH
!!                             OF ALL BOUNDARY POINTS
!! @param[out]    IERR         0 IF NO ERROR DURING THE EXECUTION
      SUBROUTINE GET_BND_NUMBERING
     &(FFORMAT,FID,TYP_BND_ELEM,NPTFR,NBOR,IERR)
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
      INTEGER,          INTENT(IN)  :: FID, NPTFR, TYP_BND_ELEM
      INTEGER,          INTENT(INOUT) :: NBOR(NPTFR)
      INTEGER,          INTENT(OUT) :: IERR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IF((TYP_BND_ELEM.EQ.TYPE_NULL).OR.(NPTFR.EQ.0)) RETURN
!
      SELECT CASE (FFORMAT(1:7))
        CASE ('SERAFIN')
          CALL GET_BND_NUMBERING_SRF(FID,TYP_BND_ELEM,NPTFR,NBOR,IERR)
        CASE ('MED    ')
          CALL GET_BND_NUMBERING_MED(FID,TYP_BND_ELEM,NPTFR,NBOR,IERR)
        CASE ('CGNS   ')
          CALL GET_BND_NUMBERING_CGNS(FID,TYP_BND_ELEM,NPTFR,NBOR,IERR)
        CASE DEFAULT
          IERR = HERMES_UNKNOWN_FILE_FORMAT_ERR
          WRITE(ERROR_MESSAGE,*)
     &         'GET_BND_NUMBERING: BAD FILE FORMAT: ',FFORMAT
          RETURN
      END SELECT
!
!-----------------------------------------------------------------------
!
      RETURN
      END

