!> @brief Read an ASCII file untile the line does not start with the
!!        character comment given as argument
!!
!! @param[in]     IFIC    File id
!! @param[in]     COMMENT First character of a comment line
!! @param[out]    IERR    Error id
      SUBROUTINE SKIP_COMMENT_LINE
     &(IFIC, COMMENT, IERR)
!
        IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
        INTEGER, INTENT(IN) :: IFIC
        CHARACTER(LEN=1), INTENT(IN) :: COMMENT
        INTEGER, INTENT(OUT) :: IERR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
        CHARACTER(LEN=200) :: LINE
!
        READ(IFIC,*,IOSTAT=IERR) LINE
        IF(IERR.NE.0) RETURN
!
        DO WHILE(LINE(1:1).EQ.COMMENT(1:1))
          READ(IFIC,*,IOSTAT=IERR) LINE
          IF(IERR.NE.0) RETURN
        ENDDO
        BACKSPACE(IFIC)
      END SUBROUTINE
