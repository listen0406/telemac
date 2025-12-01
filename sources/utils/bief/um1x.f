!> @brief END OF THE OPERATIONS FOR DIAGONAL PRECONDITIONING
!!        WITH THE CONDENSED MATRIX  (OR ANY SIMILAR OPERATION).
!!
!! @verbatim
!!                   -1   PRIME
!!    OPERATION X = U    X
!!    EXAMPLE OF A BLOCK OF 4:
!!              (   I     D12  )
!!              (              )
!!         U =  (              )
!!              (              )
!!              (   0      I   )
!!                                   PRIME          PRIME         PRIME
!!              (   I    -D12  ) ( X1      )    ( X1    -   D12 X2 )
!!  -1  PRIME   (              ) (         )    (                  )
!! U   X     =  (              ) (         )  = (                  )
!!              (              ) (   PRIME )    (                  )
!!              (   0      I   ) ( X2      )    ( X2               )
!! @endverbatim
!!
!! @param[in,out] X X AND X' (IN SITU TRANSFORMATION)
!! @param[in]     D BLOCK OF DIAGONAL MATRICES
!! @param[in]     S 2 : BLOCK WITH 4 MATRICES
!!                  3 : BLOCK WITH 9 MATRICES
      SUBROUTINE UM1X
     &(X,D,S)
!
      USE BIEF, EX_UM1X => UM1X
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     STRUCTURES OF VECTORS OR BLOCKS OF VECTORS
!
      INTEGER, INTENT(IN)           :: S
      TYPE(BIEF_OBJ), INTENT(INOUT) :: X
      TYPE(BIEF_OBJ), INTENT(IN)    :: D
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     BLOCKS OF 4 MATRICES:
!
      IF(S.EQ.2) THEN
!
!     BLOCKS OF 4 MATRICES:
!
        CALL UM1X04(X%ADR(1)%P,X%ADR(2)%P,D%ADR(3)%P)
!
      ELSEIF(S.EQ.3) THEN
!
!     BLOCKS OF 9 MATRICES:
!
        CALL UM1X09(X%ADR(1)%P,X%ADR(2)%P,X%ADR(3)%P,
     &              D%ADR(4)%P,D%ADR(5)%P,D%ADR(7)%P)
!
      ELSE
!
!-----------------------------------------------------------------------
!
!  ERROR
!
        WRITE(LU,200) S
200     FORMAT(1X,'UM1X (BIEF) : UNEXPECTED S :',1I6)
        CALL PLANTE(1)
        STOP
!
      ENDIF
!
!-----------------------------------------------------------------------
!                                                            -1
      RETURN
      END
