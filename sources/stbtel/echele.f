!                       *****************
                        SUBROUTINE ECHELE
!                       *****************
!
     &(IKLE, IEL1 , IEL2 )
!
!***********************************************************************
! STBTEL V5P2
!***********************************************************************
!
!brief    Swap numbers for two elements
!
!history  J-M HERVOUET (LNH)
!+        28/08/89
!+        V5P2
!+   Creation of the subroutine.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| IKLE          |<->| GLOBAL NUMBERING OF ALL NODES BY ELEMENT
!| IEL1, IEL2    |-->| NODE NUMBERS TO BE SWAPPED
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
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
