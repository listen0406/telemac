!> @brief SCALAR PRODUCT AND CALCULATE ROUNDING ERROR.
!!
!! @param[in]     A DOUBLE PRECISION SCALAR
!! @param[in]     B DOUBLE PRECISION SCALAR
!! @param[out]    X DOUBLE PRECISION PRODUCT RESULT
!! @param[out]    Y DOUBLE PRECISION ROUNDING ERROR
      SUBROUTINE TWOPROD
     &(A,B,X,Y)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN)  :: A,B
      DOUBLE PRECISION, INTENT(OUT) :: X,Y
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION AH,AL,BH,BL
!
!-----------------------------------------------------------------------
!
      AH = 0.D0
      AL = 0.D0
      BH = 0.D0
      BL = 0.D0
      X = A*B
      CALL SPLIT_VELTKAMP(A,AH,AL)
      CALL SPLIT_VELTKAMP(B,BH,BL)
      Y = AL*BL-(((X-AH*BH)-AL*BH)-AH*BL)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
