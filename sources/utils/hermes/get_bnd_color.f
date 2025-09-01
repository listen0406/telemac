!> @brief Returns an array containing
!!        The color of each boundary element
!!
!! @param[in]     FFORMAT      FORMAT OF THE FILE
!! @param[in]     FID          FILE DESCRIPTOR
!! @param[in]     TYP_BND_ELEM TYPE OF THE BOUNDARY ELEMENT
!! @param[in]     NELEBD       NUMBER OF BOUNDARY ELEMENTS
!! @param[in,out] COLOR        Boundary color
!! @param[out]    IERR         0 IF NO ERROR DURING THE EXECUTION
      SUBROUTINE GET_BND_COLOR
     &(FFORMAT,FID,TYP_BND_ELEM,NELEBD,COLOR,IERR)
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
      INTEGER,          INTENT(IN)  :: FID, NELEBD, TYP_BND_ELEM
      INTEGER,          INTENT(INOUT) :: COLOR(NELEBD)
      INTEGER,          INTENT(OUT) :: IERR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I

      DO I=1,NELEBD
        COLOR(I) = I
      ENDDO
!
      SELECT CASE (FFORMAT(1:7))
        CASE ('SERAFIN')
          CALL GET_BND_COLOR_SRF(FID,TYP_BND_ELEM,NELEBD,COLOR,IERR)
        CASE ('MED    ')
          CONTINUE
        CASE ('CGNS   ')
          CONTINUE
        CASE DEFAULT
          IERR = HERMES_UNKNOWN_FILE_FORMAT_ERR
          WRITE(ERROR_MESSAGE,*)
     &       'GET_BND_NUMBERING: BAD FILE FORMAT: ',FFORMAT
          RETURN
      END SELECT
!
!-----------------------------------------------------------------------
!
      RETURN
      END


