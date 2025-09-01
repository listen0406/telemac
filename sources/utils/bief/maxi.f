!> @brief LOOKS FOR THE GREATEST VALUE IN ARRAY X
!!        OF DIMENSION NPOIN.
!!
!! @param[in,out] XMAX  THE MAXIMUM
!! @param[in,out] IMAX  INDEX OF MAXIMUM
!! @param[in]     X     ARRAY WITH VALUES TO LOOK AT
!! @param[in]     NPOIN DIMENSION OF ARRAY X
      SUBROUTINE MAXI
     &( XMAX , IMAX , X , NPOIN )
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NPOIN
      INTEGER, INTENT(INOUT)          :: IMAX
      DOUBLE PRECISION, INTENT(INOUT) :: XMAX
      DOUBLE PRECISION, INTENT(IN)    :: X(NPOIN)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
!
!-----------------------------------------------------------------------
!
      XMAX = X(1)
      IMAX = 1
!
      DO I = 2 , NPOIN
!
        IF(X(I).GT.XMAX) THEN
          IMAX = I
          XMAX = X(I)
        ENDIF
!
      ENDDO ! I
!
!-----------------------------------------------------------------------
!
      RETURN
      END
