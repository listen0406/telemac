!> @brief Replace space by underscore in string
!!
!! @param[in,out] STRING THE CHARACTER ARRAY TO CHANGE
!! @param[in]     N      SIZE OF STRING
      SUBROUTINE BLANC2USCORE(STRING,N)
!
      USE DECLARATIONS_SPECIAL
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: N
      CHARACTER(LEN=N), INTENT(INOUT) :: STRING
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: I
!
!-----------------------------------------------------------------------
!
      DO I=1,N
        IF(STRING(I:I).EQ.' ') STRING(I:I) = '_'
      ENDDO
!
!-----------------------------------------------------------------------
!
      END SUBROUTINE BLANC2USCORE

