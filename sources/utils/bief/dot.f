!> @brief SCALAR PRODUCT OF VECTORS X AND Y OF SIZE NPOIN.
!!
!! @param[in]     NPOIN TAILLE DE X ET Y
!! @param[in]     X     FIRST DOUBLE PRECISION VECTOR
!! @param[in]     Y     SECOND DOUBLE PRECISION VECTOR
      DOUBLE PRECISION FUNCTION DOT
     &(NPOIN,X,Y)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPOIN
      DOUBLE PRECISION, INTENT(IN) :: X(NPOIN),Y(NPOIN)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
!
!-----------------------------------------------------------------------
!
      DOT = 0.D0
!
      DO I = 1 , NPOIN
        DOT = DOT + X(I) * Y(I)
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
