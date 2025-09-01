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
      AH=0.D0
      AL=0.D0
      BH=0.D0
      BL=0.D0
      X=A*B
      CALL SPLIT(A,AH,AL)
      CALL SPLIT(B,BH,BL)
      Y=AL*BL-(((X-AH*BH)-AL*BH)-AH*BL)
!
!
!-----------------------------------------------------------------------
!
      END
!
!-----------------------------------------------------------------------
!
      SUBROUTINE SPLIT
     &  (A,X,Y)
!
        DOUBLE PRECISION, INTENT(IN)  :: A
        DOUBLE PRECISION, INTENT(OUT) :: X,Y
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
        DOUBLE PRECISION Z
        INTEGER CONSTANTE
!
!-----------------------------------------------------------------------
!
        CONSTANTE= 134217729
        Z=0.D0
        Z=CONSTANTE*A
        X=Z-(Z-A)
        Y=A-X
!
      END SUBROUTINE SPLIT
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
