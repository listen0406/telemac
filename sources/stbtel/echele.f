!> @brief Swap numbers for two elements
!!
!! @param[in,out] IKLE Global numbering of all nodes by element
!! @param[in]     IEL1 First element number
!! @param[in]     IEL2 Second element number
      SUBROUTINE ECHELE
     &(IKLE, IEL1 , IEL2 )
!
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_STBTEL
      IMPLICIT NONE
!
      INTEGER, INTENT(IN) :: IEL1 , IEL2
      INTEGER, INTENT(INOUT) :: IKLE(NELMAX,4)
!
      INTEGER STO(4), I
!
!
!=======================================================================
!
      DO I = 1 , NDP
        STO(I) = IKLE(IEL1,I)
        IKLE(IEL1,I) = IKLE(IEL2,I)
        IKLE(IEL2,I) = STO(I)
      ENDDO
!
!=======================================================================
!
      RETURN
      END
