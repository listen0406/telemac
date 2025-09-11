!> @brief Reads the connectivity of the boundary elements
!!
!! @param[in]     FFORMAT      FORMAT OF THE FILE
!! @param[in]     FID          FILE DESCRIPTOR
!! @param[in]     TYP_BND_ELEM TYPE OF THE BOUNDARY ELEMENTS
!! @param[in]     NELEBD       NUMBER OF BOUNDARY ELEMENTS
!! @param[in]     NDP          NUMBER OF POINTS PER ELEMENT
!! @param[in,out] IKLE_BND     THE CONNECTIVITY OF THE BOUNDARY ELEMENTS
!! @param[out]    IERR         0 IF NO ERROR DURING THE EXECUTION
      SUBROUTINE GET_BND_CONNECTIVITY
     &(FFORMAT,FID,TYP_BND_ELEM,NELEBD,NDP,IKLE_BND,IERR)
!
      USE UTILS_SERAFIN
      USE UTILS_MED
      USE UTILS_CGNS
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=8), INTENT(IN) :: FFORMAT
      INTEGER, INTENT(IN) :: FID,TYP_BND_ELEM,NELEBD,NDP
      INTEGER, INTENT(INOUT) :: IKLE_BND(NDP*NELEBD)
      INTEGER, INTENT(OUT) :: IERR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IF((TYP_BND_ELEM.EQ.TYPE_NULL).OR.(NELEBD.EQ.0)) RETURN
!
      SELECT CASE (FFORMAT(1:7))
        CASE ('SERAFIN')
          CALL GET_BND_CONNECTIVITY_SRF(FID, TYP_BND_ELEM,NELEBD,NDP,
     &                          IKLE_BND,IERR)
        CASE ('MED    ')
          CALL GET_BND_CONNECTIVITY_MED(FID, TYP_BND_ELEM,NELEBD,NDP,
     &                          IKLE_BND,IERR)
        CASE ('CGNS   ')
          CALL GET_BND_CONNECTIVITY_CGNS(FID, TYP_BND_ELEM,NELEBD,NDP,
     &                          IKLE_BND,IERR)
        CASE DEFAULT
          IERR = HERMES_UNKNOWN_FILE_FORMAT_ERR
          WRITE(ERROR_MESSAGE,*)
     & 'GET_BND_CONNECTIVITY: BAD FILE FORMAT: ', FFORMAT
          RETURN
      END SELECT
!
!-----------------------------------------------------------------------
!
      RETURN
      END
