!> @brief MODIFIES THE COORDINATES OF THE POINTS IN THE MESH.
!!
!! @warning DO NOT PERFORM ROTATIONS AS IT WILL CHANGE
!!          THE NUMBERING OF THE LIQUID BOUNDARIES
!!
!! @param[in,out] X     ABSCISSAE OF POINTS IN THE MESH
!! @param[in,out] Y     ORDINATES OF POINTS IN THE MESH
!! @param[in]     NPOIN NUMBER OF POINTS IN THE MESH
      SUBROUTINE USER_CORRXY
     & (X,Y,NPOIN)
!
      USE BIEF, EX_USER_CORRXY => USER_CORRXY
!
!     OTHER DATA ARE AVAILABLE WITH THE DECLARATIONS OF EACH PROGRAM
!
!     USE DECLARATIONS_TELEMAC2D
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPOIN
      DOUBLE PRECISION, INTENT(INOUT) :: X(NPOIN),Y(NPOIN)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
!
!-----------------------------------------------------------------------
!
      DO I = 1 , NPOIN
        X(I)=X(I)*274.87D0/300.D0
        Y(I)=Y(I)*274.87D0/300.D0
      ENDDO
!
!-----------------------------------------------------------------------
!
      WRITE(LU,*)'CORRXY (BIEF): MODIFICATION OF COORDINATES'
      WRITE(LU,*)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
