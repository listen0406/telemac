#ifdef COMPAD_SYMBOLIC_LINSOLVE
#  undef COMPAD_SYMBOLIC_LINSOLVE
#endif COMPAD_SYMBOLIC_LINSOLVE

#if defined COMPAD_DCO_T1S
#  define COMPAD_SYMBOLIC_LINSOLVE
#endif

#if defined COMPAD_DCO_T1S_FD
#  undef COMPAD_SYMBOLIC_LINSOLVE
#endif


#ifdef COMPAD_SYMBOLIC_LINSOLVE
#  include 'ad_solve_deep_copy_bief_obj.f'
#  include 'ad_solve_T1X_set_bief_obj.f'
#  include 'ad_solve_T1X_set_int_bief_obj.f'
#endif COMPAD_SYMBOLIC_LINSOLVE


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
#ifdef COMPAD_SYMBOLIC_LINSOLVE
!
!     LOCAL BIEF_OBJ
!
      TYPE(BIEF_OBJ)                :: A0, B0, XS
      TYPE(BIEF_OBJ)                :: A1, B1, X1A, X1B
!
!     LOCAL INTEGERS
!
      INTEGER, PARAMETER            :: NIX = 0
#endif COMPAD_SYMBOLIC_LINSOLVE

!
!-----------------------------------------------------------------------
!
!     DENY REQUEST OF SYMBOLIC LINEAR SOLVER IF NOT AVAILABLE
!
#ifndef COMPAD_SYMBOLIC_LINSOLVE
      AD_SYMBLINSOLV = .FALSE.
#endif COMPAD_SYMBOLIC_LINSOLVE
!
!-----------------------------------------------------------------------
!
!     CHECK IF SYMBOLIC LINEAR SOLVER IS **NOT**  REQUESTED
!
      IF ( .NOT. AD_SYMBLINSOLV ) THEN
!
         WRITE(LU,*)' AD_SOLVE SYMBOLIC LINEAR SOLVER ::  not requested'
!
!       0.1 SOLVE ORIGINAL SYSTEM
!
         CALL SOLVE(X,A,B,TB,CFG,INFOGR,MESH,AUX)
!
         RETURN
!
      END IF
!      
!
!-----------------------------------------------------------------------
!
#ifdef COMPAD_SYMBOLIC_LINSOLVE
!
      WRITE(LU,*)' AD_SOLVE SYMBOLIC LINEAR SOLVER ::  REQUESTED'
!
!     1. SYMBOLIC LINEAR SOLVER
!
!     1.1  TURN OF OTHER STABILISERS
      AD_LINSOLV_RESETDERIV               = .FALSE.
      AD_LINSOLV_DERIVATIVE_CONVERGENCE   = .FALSE.
!
!-----------------------------------------------------------------------
!
!     1.2 CREATE DEEP COPIES OF REQUIRED BIEF_OBJ
!
      CALL  AD_SOLVE_DEEP_COPY_BIEF_OBJ( A0,  A, 1 )
      CALL  AD_SOLVE_DEEP_COPY_BIEF_OBJ( A1,  A, 1 )
      CALL  AD_SOLVE_DEEP_COPY_BIEF_OBJ( B0,  B, 1 )
      CALL  AD_SOLVE_DEEP_COPY_BIEF_OBJ( B1,  B, 1 )
      CALL  AD_SOLVE_DEEP_COPY_BIEF_OBJ( X1A, X, 1 )
      CALL  AD_SOLVE_DEEP_COPY_BIEF_OBJ( X1B, X, 1 )
      CALL  AD_SOLVE_DEEP_COPY_BIEF_OBJ( XS,  X, 1 )

!
!-----------------------------------------------------------------------
!
!     SET TANGENTS OF COPIES TO ZERO
!
      CALL  AD_SOLVE_T1X_SET_INT_BIEF_OBJ( A0,  1, 0, 1 )
      CALL  AD_SOLVE_T1X_SET_INT_BIEF_OBJ( B0,  1, 0, 1 )
      CALL  AD_SOLVE_T1X_SET_INT_BIEF_OBJ( XS,  1, 0, 1 )
!
!-----------------------------------------------------------------------
!
!     COMPUTE PRIMAL SOLUTION
!
      CALL SOLVE(XS,A0,B0,TB,CFG,INFOGR,MESH,AUX)
!      CALL  AD_SOLVE_T1X_SET_INT_BIEF_OBJ( XS,  1, 0, 1 )

!
!-----------------------------------------------------------------------
!
!     SOLVE LINEAR SYSTEM TO GET PARTIAL OF XS wrt. RHS B
!
      CALL  AD_SOLVE_T1X_SET_INT_BIEF_OBJ( X1B, 0, 0, 1 )
      CALL  AD_SOLVE_T1X_SET_INT_BIEF_OBJ( X1B, 1, 0, 1 )
      CALL  AD_SOLVE_T1X_SET_INT_BIEF_OBJ( A1,  1, 0, 1 )
      CALL  AD_SOLVE_T1X_SET_INT_BIEF_OBJ( B1,  1, 0, 1 )
      CALL  AD_SOLVE_T1X_SET_BIEF_OBJ( B1, 0, B, 1, 1 )
      
      CALL SOLVE(X1B,A1,B1,TB,CFG,INFOGR,MESH,AUX)
      
!
!-----------------------------------------------------------------------
!
!     SOLVE LINEAR SYSTEM TO GET PARTIAL OF XS wrt. SYSTEM MATRIX A
!
      CALL  AD_SOLVE_T1X_SET_INT_BIEF_OBJ( X1A, 0, 0, 1 )
      CALL  AD_SOLVE_T1X_SET_INT_BIEF_OBJ( X1A, 1, 0, 1 )

      CALL  AD_SOLVE_T1X_SET_INT_BIEF_OBJ( B1,  0, 0, 1 )
      CALL  AD_SOLVE_T1X_SET_INT_BIEF_OBJ( B1,  1, 0, 1 )

      CALL  AD_SOLVE_T1X_SET_BIEF_OBJ( A1, 0, A, 1, 1 )
      CALL  AD_SOLVE_T1X_SET_INT_BIEF_OBJ( A1,  1, 0, 1 )

      CALL MATRBL( 'X=X+CAY ', X=B1 , A=A1, Y=XS, C=-1.D0, MESH=MESH )
      
!      CALL  AD_SOLVE_T1X_SET_BIEF_OBJ( A1, 0, A, 1, 1 )
!      CALL  AD_SOLVE_T1X_SET_INT_BIEF_OBJ( A1,  1, 0, 1 )

!      CALL  AD_SOLVE_T1X_SET_INT_BIEF_OBJ( TB, 0, 0, 1 )
!      CALL  AD_SOLVE_T1X_SET_INT_BIEF_OBJ( TB, 1, 0, 1 )

!      CALL SOLVE(X1A,A1,B1,TB,CFG,INFOGR,MESH,AUX)
      
      CALL SOLVE(X1A,A0,B1,TB,CFG,INFOGR,MESH,AUX)
      
!
!-----------------------------------------------------------------------
!
!     ASSEMBLE FINAL A AND B (INOUT)
!      
      CALL  AD_SOLVE_T1X_SET_BIEF_OBJ( A, 0, A0, 0, 1 )
      CALL  AD_SOLVE_T1X_SET_BIEF_OBJ( A, 1, A0, 1, 1 )
!
      CALL  AD_SOLVE_T1X_SET_BIEF_OBJ( B, 0, B0, 0, 1 )
      CALL  AD_SOLVE_T1X_SET_BIEF_OBJ( B, 1, B0, 1, 1 )
!
!-----------------------------------------------------------------------
!
!     ASSEMBLE SOLUTION AND ITS TANGENTS
!      
      CALL  AD_SOLVE_T1X_SET_BIEF_OBJ( X, 0, XS, 0, 1 )
!
!      CALL  AD_SOLVE_T1X_SET_INT_BIEF_OBJ( X,  1, 0, 1 )

      CALL OS( 'X=X+Y   ' , X=X1B, Y=X1A )
      CALL  AD_SOLVE_T1X_SET_BIEF_OBJ( X, 1, X1B, 0, 1 )
      
      return
!
!-----------------------------------------------------------------------
!
#endif COMPAD_SYMBOLIC_LINSOLVE
      RETURN

      END
