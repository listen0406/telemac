!> @brief Returns the number of point per element of type typ_elem
!!
!! @param[in]     FFORMAT  FORMAT OF THE FILE
!! @param[in]     FID      FILE DESCRIPTOR
!! @param[in]     TYP_ELEM TYPE OF THE ELEMENT
!! @param[out]    NDP      THE NUMBER OF POINT PER ELEMENT
!! @param[out]    IERR     0 IF NO ERROR DURING THE EXECUTION
      SUBROUTINE GET_MESH_NPOIN_PER_ELEMENT
     &(FFORMAT,FID,TYP_ELEM,NDP,IERR)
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
      INTEGER,          INTENT(IN)  :: TYP_ELEM
      INTEGER,          INTENT(OUT) :: NDP
      INTEGER,          INTENT(OUT) :: IERR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      NDP = 0
      SELECT CASE (FFORMAT(1:7))
        CASE ('SERAFIN')
          CALL GET_MESH_NPOIN_PER_ELEMENT_SRF(FID, TYP_ELEM, NDP, IERR)
        CASE ('MED    ')
          CALL GET_MESH_NPOIN_PER_ELEMENT_MED(TYP_ELEM, NDP, IERR)
        CASE ('CGNS   ')
          CALL GET_MESH_NPOIN_PER_ELEMENT_CGNS(FID, TYP_ELEM, NDP, IERR)
        CASE DEFAULT
          IERR = HERMES_UNKNOWN_FILE_FORMAT_ERR
          WRITE(ERROR_MESSAGE,*)
     &      'GET_MESH_NPOIN_PER_ELEMENT: BAD FILE FORMAT: ',FFORMAT
          RETURN
      END SELECT
!
!-----------------------------------------------------------------------
!
      RETURN
      END
