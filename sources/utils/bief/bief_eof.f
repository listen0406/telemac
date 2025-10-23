!> @brief DETECTS THE END OF A FILE:
!!        IF EOF = .TRUE.  : HAS REACHED END OF FILE,
!!        IF EOF = .FALSE. : CAN CARRY ON.
!!
!! @param[in]     LUNIT LOGICAL INUT OF FILE TO BE READ
      LOGICAL FUNCTION BIEF_EOF
     &(LUNIT)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: LUNIT
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      BIEF_EOF = .FALSE.
!
      READ(UNIT=LUNIT,ERR=100,END=100)
      BACKSPACE(UNIT=LUNIT,ERR=101)
      RETURN
!
100   CONTINUE
!
      BIEF_EOF=.TRUE.
      RETURN
!
101   CONTINUE
!
      WRITE(LU,*) 'ERROR IN FUNCTION EOF (BIEF) ERROR IN BACKSPACE'
      WRITE(LU,*) 'AFTER A CORRECT READ, COMPILER ERROR ?'
      WRITE(LU,*) 'A TENTATIVE BIEF_EOF=.TRUE. IS RETURNED'
      BIEF_EOF=.TRUE.
!
!-----------------------------------------------------------------------
!
      RETURN
      END
