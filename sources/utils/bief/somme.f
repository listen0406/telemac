!> @brief SUMS THE COMPONENTS OF A VECTOR
!!        (ALSO SEE SOMME2 AND SUM).
!!
!! @param[in]     NPX SIZE OF X
!! @param[in]     X   ARRAY TO SUM
      DOUBLE PRECISION FUNCTION SOMME
     &( X , NPX )
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
      INTEGER NPX,I
!
      DOUBLE PRECISION X(*)
!
!-----------------------------------------------------------------------
!
        SOMME = 0.D0
        DO I = 1 , NPX
          SOMME = SOMME + X(I)
        ENDDO ! I
!
!-----------------------------------------------------------------------
!
      RETURN
      END
