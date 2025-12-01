!> @brief SUMS UP THE TERMS OF MATRIX A, BY LINE.
!!        MULTIPLIES THE RESULT BY XMUL.
!!        TO DO SO SIMPLY DOES DIAG = A X (X VECTOR EQUAL TO XMUL).
!!
!! @param[in,out] DIAG RESULTING VECTOR
!! @param[in]     A    MATRIX
!! @param[in,out] MESH MESH STRUCTURE
!! @param[in]     XMUL COEFFICIENT FOR MULTIPLICATION
      SUBROUTINE LUMP
     &(DIAG,A,MESH,XMUL)
!
      USE BIEF, EX_LUMP => LUMP
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!!++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
!
      DOUBLE PRECISION, INTENT(IN)   :: XMUL
      TYPE(BIEF_OBJ), INTENT(IN)     :: A
      TYPE(BIEF_OBJ), INTENT(INOUT)  :: DIAG
      TYPE(BIEF_MESH), INTENT(INOUT) :: MESH
!
!!++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
!
      DOUBLE PRECISION C
!
!-----------------------------------------------------------------------
!
      IF(A%ELMLIN.NE.A%ELMCOL) THEN
        WRITE(LU,51)
51      FORMAT(1X,'LUMP (BIEF) : A IS NOT A SQUARE MATRIX')
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
      CALL CPSTVC(A%D,DIAG)
!
!-----------------------------------------------------------------------
!
!  BUILDS A VECTOR THAT IS XMUL EVERYWHERE
!
      CALL OS( 'X=C     ', X=DIAG , C=XMUL )
!
!  DIAG IS THE PRODUCT OF A BY THIS VECTOR
!  DIAG HERE PLAYS THE ROLE OF X AND Y (CAN BE DONE)
!
      CALL MATVEC('X=AY    ',DIAG,A,DIAG,C,MESH,.TRUE.)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
