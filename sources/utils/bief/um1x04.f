!> @brief SEE UM1X.
!!
!! @param[in,out] X1  UPPER UNKNOWN
!! @param[in]     X2  LOWER UNKNOWN
!! @param[in]     D12 UPPER DIAGONALE
      SUBROUTINE UM1X04
     &(X1,X2,D12)
!
      USE BIEF, EX_UM1X04 => UM1X04
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!  STRUCTURES OF VECTORS
!
      TYPE(BIEF_OBJ), INTENT(INOUT) :: X1
      TYPE(BIEF_OBJ), INTENT(IN)    :: X2,D12
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CALL OS( 'X=X-YZ  ' , X=X1 , Y=X2 , Z=D12 )
!
!-----------------------------------------------------------------------
!
      RETURN
      END
