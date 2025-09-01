!> @brief SUMS THE COMPONENTS OF A VECTOR WHILE MINIMISING
!!        THE TRUNCATION ERRORS.+
!!
!! @par References
!! - GOLDBERG, DAVID  1991. WHAT EVERY COMPUTER SCIENTIST
!!   SHOULD KNOW   ABOUT FLOATING-POINT ARITHMETIC, ACM  COMPUTING
!!   SURVEYS, 23(1), PP5-48 (CORRIGENDUM, COMPUTING SURVEYS, 1991, 23(3))
!!   (ARTICLE REPRODUCED IN THE NUMERICAL COMPUTATION GUIDE OF SUN
!!   MICROSYSTEM, HTTP://DOCS.SUN.COM )
!! - KNUTH, D.E. 1981. THE ART OF PROGRAMMING.
!!   ADDISON-WESLEY, READING, MASS., VOL. II, 2ND ED.
!!   PROOF P 572
!!
!! @param[in]     NPX SIZE OF X
!! @param[in]     X   ARRAY TO SUM
      DOUBLE PRECISION FUNCTION SOMME2
     &( X , NPX )
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPX
!
      DOUBLE PRECISION, INTENT(IN) :: X(*)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
      DOUBLE PRECISION C,Y,T
!
!-----------------------------------------------------------------------
! KAHAN SUMMATION FORMULA
!
      SOMME2 = X(1)
      C = 0.D0
      DO I = 2 , NPX
        Y = X(I) - C
        T = SOMME2 + Y
        C = (T - SOMME2) - Y
        SOMME2 = T
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
