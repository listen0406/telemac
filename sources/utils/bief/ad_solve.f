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
#  define AD_BIEF_OBJ_PRINT
#  include 'ad_solve_print_bief_obj.f'
#  undef AD_BIEF_OBJ_DIFF_PRINT
#  define AD_BIEF_OBJ_DIFF_PRINT 
#    include 'ad_solve_diff_print_bief_obj.f'
#    include 'ad_solve_diff_int_print_bief_obj.f'
#  undef AD_BIEF_OBJ_DIFF_PRINT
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
!   addional for testing
      TYPE(BIEF_OBJ)                :: A00, B00
!
!     LOCAL INTEGERS
!
      INTEGER, PARAMETER            :: NIX = 0, VAL=0, DRV=1, ALL=-1
      INTEGER                       :: I
#endif COMPAD_SYMBOLIC_LINSOLVE
      INTEGER, SAVE                 :: CNT = 0

!
!-----------------------------------------------------------------------
!
!     DENY REQUEST OF SYMBOLIC LINEAR SOLVER IF NOT AVAILABLE
!
#ifndef COMPAD_SYMBOLIC_LINSOLVE
      AD_SYMBLINSOLV = .FALSE.
#endif COMPAD_SYMBOLIC_LINSOLVE
      CNT = CNT + 1
!
!-----------------------------------------------------------------------
!
!     CHECK IF SYMBOLIC LINEAR SOLVER IS **NOT**  REQUESTED
!
!      CALL AD_PRINT_BIEF_OBJ( X, 1, "X (INPUT)", "" )
!      CALL AD_PRINT_BIEF_OBJ( A, 1, "A (INPUT)", "" )

      IF ( .NOT. AD_SYMBLINSOLV ) THEN
!
         WRITE(LU,*)' AD_SOLVE SYMBOLIC LINEAR SOLVER (', CNT,
     $        ')  ::  not requested'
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
      WRITE(LU,*)' AD_SOLVE SYMBOLIC LINEAR SOLVER  (', CNT,
     $        ') ::  REQUESTED'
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
      CALL AD_DEEP_COPY_BIEF_OBJ( A00, A, CNT,1 )
      CALL AD_DEEP_COPY_BIEF_OBJ( B00, B, CNT,1 )

      CALL AD_DEEP_COPY_BIEF_OBJ( A0,  A, CNT,1 )
      CALL AD_DEEP_COPY_BIEF_OBJ( A1,  A, CNT,1 )
      CALL AD_DEEP_COPY_BIEF_OBJ( B0,  B, CNT,1 )
      CALL AD_DEEP_COPY_BIEF_OBJ( B1,  B, CNT,1 )
      CALL AD_DEEP_COPY_BIEF_OBJ( X1A, X, CNT,1 )
      CALL AD_DEEP_COPY_BIEF_OBJ( X1B, X, CNT,1 )
      CALL AD_DEEP_COPY_BIEF_OBJ( XS,  X, CNT,1 )

      CALL AD_PRINT_BIEF_OBJ( X,  CNT,1,'','')

      CALL AD_DIFF_PRINT_BIEF_OBJ( X,ALL, X1A,ALL, CNT,1,'X <--> X1A','')
      CALL AD_DIFF_PRINT_BIEF_OBJ( X,ALL, X1B,ALL, CNT,1,'X <--> X1B','')
      CALL AD_DIFF_PRINT_BIEF_OBJ( X,ALL, XS ,ALL, CNT,1,'X <--> XS ','')
      CALL AD_DIFF_PRINT_BIEF_OBJ( B,ALL, B0 ,ALL, CNT,1,'B <--> B0 ','')
      CALL AD_DIFF_PRINT_BIEF_OBJ( B,ALL, B1 ,ALL, CNT,1,'B <--> B1 ','')
      CALL AD_DIFF_PRINT_BIEF_OBJ( A,ALL, A0 ,ALL, CNT,1,'A <--> A0 ','')
      CALL AD_DIFF_PRINT_BIEF_OBJ( A,ALL, A1 ,ALL, CNT,1,'A <--> A1 ','')
!
!-----------------------------------------------------------------------
!
!     SET TANGENTS OF COPIES TO ZERO
!
      CALL AD_T1X_SET_INT_BIEF_OBJ( A0,DRV, 0, 1 )
      CALL AD_T1X_SET_INT_BIEF_OBJ( B0,DRV, 0, 1 )
      CALL AD_T1X_SET_INT_BIEF_OBJ( XS,DRV, 0, 1 )

      CALL AD_DIFF_INT_PRINT_BIEF_OBJ(A0 ,DRV, 0, CNT,1,'A0 <--> 0','')
      CALL AD_DIFF_INT_PRINT_BIEF_OBJ(B0 ,DRV, 0, CNT,1,'B0 <--> 0','')
      CALL AD_DIFF_INT_PRINT_BIEF_OBJ(XS ,DRV, 0, CNT,1,'XS <--> 0','')
!
!-----------------------------------------------------------------------
!
!     COMPUTE PRIMAL SOLUTION
!
      CALL SOLVE(XS,A0,B0,TB,CFG,INFOGR,MESH,AUX)
!
!     DIFFERS SOLUTION XS FROM STARTING POINT X ???
!      CALL AD_DIFF_PRINT_BIEF_OBJ( X,ALL, XS ,ALL, CNT,1,'X <--> XS ','')
!
!     TANGENTS OF SOLUTION STILL ZERO ???
!      CALL AD_DIFF_INT_PRINT_BIEF_OBJ(XS ,DRV,  0, CNT,1,'XS <--> 0','')
!      CALL AD_T1X_SET_INT_BIEF_OBJ( XS,DRV, 0, 1 )
!
!     WAS A0 OR B0 (VALUE COMPONENT)  modified during solving the system ??
!      CALL AD_DIFF_PRINT_BIEF_OBJ(A0,VAL, A00,VAL, CNT,1,'A0 <--> A00','')
!      CALL AD_DIFF_PRINT_BIEF_OBJ(B0,VAL, B00,VAL, CNT,1,'B0 <--> B00','')
!     WAS A0 OR B0 (TANGENT COMPONENT)  modified during solving the system ??
!      CALL AD_DIFF_PRINT_BIEF_OBJ(A0,DRV, A00,DRV,CNT,1,'A0 <--> A00','')
!      CALL AD_DIFF_PRINT_BIEF_OBJ(B0,DRV, B00,DRV,CNT,1,'B0 <--> B00','')
 
!
!-----------------------------------------------------------------------
!
!     SOLVE LINEAR SYSTEM TO GET PARTIAL OF XS wrt. RHS B
!
      CALL AD_T1X_SET_INT_BIEF_OBJ( X1B,VAL, 0, 1 )
      CALL AD_T1X_SET_INT_BIEF_OBJ( X1B,DRV, 0, 1 )
      CALL AD_T1X_SET_INT_BIEF_OBJ( A1, DRV, 0, 1 )
      CALL AD_T1X_SET_INT_BIEF_OBJ( B1, DRV, 0, 1 )
      CALL AD_T1X_SET_BIEF_OBJ( B1, VAL, B, DRV, 1 )
      CALL AD_DIFF_PRINT_BIEF_OBJ( B1, VAL, B , DRV,
     $           CNT,1, 'VAL(B1) <--> T1S(B) ', '' )
      
      CALL SOLVE(X1B,A1,B1,TB,CFG,INFOGR,MESH,AUX)
      
!
!-----------------------------------------------------------------------
!
!     SOLVE LINEAR SYSTEM TO GET PARTIAL OF XS wrt. SYSTEM MATRIX A
!
      CALL AD_T1X_SET_INT_BIEF_OBJ( X1A,VAL, 0, 1 )
      CALL AD_T1X_SET_INT_BIEF_OBJ( X1A,DRV, 0, 1 )

      CALL AD_T1X_SET_INT_BIEF_OBJ( B1 ,VAL, 0, 1 )
      CALL AD_T1X_SET_INT_BIEF_OBJ( B1 ,DRV, 0, 1 )

      CALL AD_T1X_SET_BIEF_OBJ( A1,VAL, A,DRV, 1 )
      CALL AD_T1X_SET_INT_BIEF_OBJ( A1,DRV, 0, 1 )

      CALL MATRBL( 'X=X+CAY ', X=B1 , A=A1, Y=XS, C=-1.D0, MESH=MESH )
!      CALL MATRBL( 'X=X+CAY ', X=B1 , A=A1, Y=XS, C=1.D0, MESH=MESH )
      
!      CALL AD_T1X_SET_BIEF_OBJ( A1,VAL, A,DRV, 1 )
!      CALL AD_T1X_SET_INT_BIEF_OBJ( A1,DRV, 0, 1 )

!      CALL AD_T1X_SET_INT_BIEF_OBJ( TB,VAL, 0, 1 )
!      CALL AD_T1X_SET_INT_BIEF_OBJ( TB,DRV, 0, 1 )

!      CALL SOLVE(X1A,A1,B1,TB,CFG,INFOGR,MESH,AUX)
      
      CALL SOLVE(X1A,A0,B1,TB,CFG,INFOGR,MESH,AUX)
      
!
!-----------------------------------------------------------------------
!
!     ASSEMBLE FINAL A AND B (INOUT)
!      
      CALL AD_T1X_SET_BIEF_OBJ( A,VAL, A0,VAL, 1 )
      CALL AD_T1X_SET_BIEF_OBJ( A,DRV, A0,DRV, 1 )
!
      CALL AD_T1X_SET_BIEF_OBJ( B,VAL, B0,VAL, 1 )
      CALL AD_T1X_SET_BIEF_OBJ( B,DRV, B0,DRV, 1 )
!
!-----------------------------------------------------------------------
!
!     ASSEMBLE SOLUTION AND ITS TANGENTS
!      
      CALL AD_T1X_SET_BIEF_OBJ( X,VAL, XS,VAL, 1 )
!
!      CALL AD_T1X_SET_INT_BIEF_OBJ( X,  1, 0, 1 )

      CALL OS( 'X=X+Y   ' , X=X1B, Y=X1A )
      CALL AD_T1X_SET_BIEF_OBJ( X,DRV, X1B,VAL, 1 )
      
      return
!
!-----------------------------------------------------------------------
!
#endif COMPAD_SYMBOLIC_LINSOLVE
      RETURN

      END
