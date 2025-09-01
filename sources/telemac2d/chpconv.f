!> @brief COMPUTES THE ADVECTION VECTOR FIELD UCONV,VCONV.
!!
!! @param[in,out] UCONV X-COMPONENT OF ADVECTION FIELD
!! @param[in,out] VCONV Y-COMPONENT OF ADVECTION FIELD
!! @param[in]     U     X-COMPONENT OF VELOCITY AT TIME N+1
!! @param[in]     V     Y-COMPONENT OF VELOCITY AT TIME N+1
!! @param[in]     UN    X-COMPONENT OF VELOCITY AT TIME N
!! @param[in]     VN    Y-COMPONENT OF VELOCITY AT TIME N
!! @param[in]     TETAU IMPLICITATION COEFFICIENT ON VELOCITY
      SUBROUTINE CHPCONV
     &(UCONV,VCONV,U,V,UN,VN,TETAU)
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN)  :: TETAU
      TYPE(BIEF_OBJ), INTENT(IN)    :: U,UN,V,VN
      TYPE(BIEF_OBJ), INTENT(INOUT) :: UCONV,VCONV
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     CREATES CONVECTION ARRAYS UCONV AND VCONV
!
      CALL OS('X=CY    ', X=UCONV, Y=UN , C=1.D0-TETAU )
      CALL OS('X=X+CY  ', X=UCONV, Y=U  , C=     TETAU )
      CALL OS('X=CY    ', X=VCONV, Y=VN , C=1.D0-TETAU )
      CALL OS('X=X+CY  ', X=VCONV, Y=V  , C=     TETAU )
!
!-----------------------------------------------------------------------
!
      RETURN
      END
