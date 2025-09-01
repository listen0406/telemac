!> @brief SEE UM1X.
!!
!! @param[in,out] X1  FIRST UNKNOWN
!! @param[in,out] X2  SECOND UNKNOWN
!! @param[in]     X3  THIRD UNKNOWN
!! @param[in]     D12 DIAGONAL
!! @param[in]     D13 DIAGONAL
!! @param[in]     D23 DIAGONAL
      SUBROUTINE UM1X09
     &(X1,X2,X3,D12,D13,D23)
!
      USE BIEF, EX_UM1X09 => UM1X09
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ), INTENT(INOUT) :: X1,X2
      TYPE(BIEF_OBJ), INTENT(IN)    :: X3,D12,D13,D23
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CALL OS( 'X=X-YZ  ' , X=X2 , Y=X3 , Z=D23 )
      CALL OS( 'X=X-YZ  ' , X=X1 , Y=X2 , Z=D12 )
      CALL OS( 'X=X-YZ  ' , X=X1 , Y=X3 , Z=D13 )
!
!-----------------------------------------------------------------------
!
      RETURN
      END
