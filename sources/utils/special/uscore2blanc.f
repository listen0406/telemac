!> @brief Replance underscore by space in string
!!
!! @param[in,out] STRING THE CHARACTER ARRAY TO CHANGE
!! @param[in]     N      SIZE OF STRING
      SUBROUTINE USCORE2BLANC(STRING,N)
!
      USE DECLARATIONS_SPECIAL
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=*), INTENT(INOUT) :: STRING
      INTEGER, INTENT(IN) :: N
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: I
!
!-----------------------------------------------------------------------
!
      DO I=1,N
        IF(STRING(I:I).EQ.'_') STRING(I:I) = ' '
      ENDDO
!
!-----------------------------------------------------------------------
!
      END SUBROUTINE USCORE2BLANC

