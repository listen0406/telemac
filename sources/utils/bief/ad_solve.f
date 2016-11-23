!                    *******************
                     SUBROUTINE AD_SOLVE
!                    *******************
!
     &(X, A,B,TB,CFG,INFOGR,MESH,AUX)
!
!***********************************************************************
! BIEF   V7P2                                               23/11/2016
!***********************************************************************
!
!brief    Wrapper for call to SOLVE to be used with Algorithmic
!+     Differentiation. See SOLVE for more details on arguments.
!+
!
!history  J.RIEHME (STCE) and S.E.BOURBAN (HRW)
!+        23/11/2016
!+        V7P2
!+        Implementation and validation
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| A              |-->| MATRIX OF THE SYSTEM (OR BLOCK OF MATRICES)
!| AUX            |-->| MATRIX FOR PRECONDITIONING.
!| B              |-->| RIGHT-HAND SIDE OF THE SYSTEM
!| CFG            |-->| STRUCTURE OF SOLVER CONFIGURATION
!|                |   | CFG%KRYLOV IS USED ONLY IF CFG%SLV = 7 (GMRES)
!| INFOGR         |-->| IF YES, PRINT A LOG.
!| MESH           |-->| MESH STRUCTURE.
!| TB             |-->| BLOCK OF VECTORS WITh AT LEAST
!|                |   | MAX(7,2+2*CFG%KRYLOV)*S VECTORS, S IS 1
!|                |   | IF A IS A MATRIX, 2 IF A BLOCK OF 4 MATRICES
!|                |   | AND 3 IF A BLOCK OF 9.
!| X              |<->| INITIAL VALUE, THEN SOLUTION
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC, ONLY : FIRST_SOLVE
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(SLVCFG), INTENT(INOUT) :: CFG
!
!     STRUCTURES OF VECTORS OR BLOCKS OF VECTORS
!
      TYPE(BIEF_OBJ), TARGET, INTENT(INOUT) :: X,B
      TYPE(BIEF_OBJ), INTENT(INOUT)         :: TB
!
!     STRUCTURES OF MATRIX OR BLOCK OF MATRICES
!
      TYPE(BIEF_OBJ), INTENT(INOUT) :: A,AUX
!
      LOGICAL, INTENT(IN) :: INFOGR
!
!     MESH STRUCTURE
!
      TYPE(BIEF_MESH), INTENT(INOUT) :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!      INTEGER
!
!   JR:   factor for TEST
!>      DOUBLE PRECISION, PARAMETER   :: FCT = 1.D0/3.D0
!
!      LOGICAL
!
!      INTRINSIC
!
!      TYPE(BIEF_OBJ), POINTER ::
!
!-----------------------------------------------------------------------
!
!  ALLOCATES THE BLOCK OF BLOCKS TBB AND THE BLOCKS IN TBB
!
      IF(FIRST_SOLVE) THEN

!      SOLVE WILL DO SWITCH FIRST_SOLVE AFTER ALLOCATING TB, ETC.
!        FIRST_SOLVE=.FALSE.
      ENDIF
!
!     0.-
!     X CAN BE AN ARRAY OR A BLOCK OF UNKNOWN
!
!-----------------------------------------------------------------------
!
!     1.- TRANSFER TANGENTS FROM INPUTS TO TEMPORARY STRUCTURES
!
!     1a. copy system matrix
!>      CALL OM( 'M=N    ' , A1 , A, ????,  1.D0, MESH )
!      CALL OM( 'M=TN   ' , A1 , A, ????,  1.D0, MESH )
!
!     1b. copy initial solution
!>      CALL OS( 'X=Y    ' , X1 , X, ????,  1.D0 )
!     1c. copy and multiply RHS by 3
!>      CALL OS( 'X=CY   ' , B1 , B, ????,  FCT )
!
!-----------------------------------------------------------------------
!
!     2. SOLVE ORIGINAL SYSTEM
!
      CALL SOLVE(X,A,B,TB,CFG,INFOGR,MESH,AUX)
!
!-----------------------------------------------------------------------
!
!     3. SOLVE TANGENT SYSTEM
!
!>      CALL SOLVE(X1,A1,B1,TB,CFG,INFOGR,MESH,AUX)
!
!-----------------------------------------------------------------------
!
!     4. CHECK SOLUTIONS
!
!     4a. scale second solution back to original right hand side
!>        CALL OS( 'X=CX   ' , X1 , X1, ????, 1.D0/FCT )
!     4b. compute difference between solutions
!>        CALL OS( 'X=X-Y  ' , X1 , X1, X, 1.D0 )
!     4c. print norm of differences
!>        PRINT *,'AD_SOLVE_TEST   NORM DIFF :: ', SQRT(DOTS(X1,X1))
!
!-----------------------------------------------------------------------
!
      RETURN
      END
