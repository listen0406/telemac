!> @brief COMPUTES MAX DIFFERENCES BETWEEN 2 COMPUTED ARRAYS.
!!
!! @param[in]     X1   ARRAY TO COMPARE WITH X2
!! @param[in]     X2   ARRAY TO COMPARE WITH X1
!! @param[out]    ERR  MAXIMUM ABSOLUTE DIFFERENCE
!! @param[out]    IERR POINT WHERE THE DIFFERENCE OCCURS
      SUBROUTINE ERRMAX
     &(X1,X2,ERR,IERR)
!
      USE BIEF_DEF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER          , INTENT(OUT) :: IERR
      DOUBLE PRECISION , INTENT(OUT) :: ERR
      TYPE (BIEF_OBJ)  , INTENT(IN)  :: X1,X2
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
!
      INTRINSIC ABS
!
!---------------------------------------------------------------------
!
      IERR=1
      ERR=-1.D0
      DO I=1,X1%DIM1
!
        IF(ABS(X1%R(I)-X2%R(I)).GT.ERR) THEN
          ERR=ABS(X1%R(I)-X2%R(I))
          IERR=I
        ENDIF
!
      ENDDO
!
!---------------------------------------------------------------------
!
      RETURN
      END
