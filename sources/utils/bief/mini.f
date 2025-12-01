!> @brief LOOKS FOR THE LOWEST VALUE IN ARRAY X
!!        OF DIMENSION NPOIN.
!!
!! @param[in,out] XMIN  THE MINIMUM
!! @param[in,out] IMIN  INDEX OF MINIMUM
!! @param[in]     X     ARRAY WITH VALUES TO LOOK AT
!! @param[in]     NPOIN DIMENSION OF X
      SUBROUTINE MINI
     &( XMIN , IMIN , X , NPOIN )
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NPOIN
      INTEGER, INTENT(INOUT)          :: IMIN
      DOUBLE PRECISION, INTENT(INOUT) :: XMIN
      DOUBLE PRECISION, INTENT(IN)    :: X(NPOIN)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
!
!-----------------------------------------------------------------------
!
      XMIN = X(1)
      IMIN = 1
!
      DO I = 2, NPOIN
!
        IF(X(I).LT.XMIN) THEN
          IMIN = I
          XMIN = X(I)
        ENDIF
!
      ENDDO ! I
!
!-----------------------------------------------------------------------
!
      RETURN
      END
