!!!#ifndef COMPAD_DCO_T1S
#ifdef COMPAD_DCO_ADSOLVE
!                    *******************
                     RECURSIVE SUBROUTINE AD_DEEP_COPY_BIEF_OBJ
!                    *******************
!
     &( SRC, TGT, RECLVL )
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     ARGUMENTS
!
      TYPE(BIEF_OBJ), INTENT(IN)    :: SRC
      TYPE(BIEF_OBJ), INTENT(OUT)   :: TGT
      INTEGER       , INTENT(IN)    :: RECLVL
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     LOCAL VARS
!
      DOUBLE PRECISION  :: r1, r2, r3
      INTEGER           :: i1, i2, i3, i
!
!       HEADER COMMON TO ALL OBJECTS
!
      TGT%KEY = SRC%KEY
      TGT%TYPE = SRC%TYPE
      TGT%FATHER = SRC%NAME
      TGT%NAME = SRC%NAME
!
      PRINT *,'AD_DEEP_COPY_BIEF_OBJ  :: ', TGT%NAME, TGT%TYPE, TGT%FATHER
!
!       FOR VECTORS
!
      TGT%NAT = SRC%NAT
      TGT%ELM = SRC%ELM
      TGT%DIM1 = SRC%DIM1
      TGT%MAXDIM1 = SRC%MAXDIM1
      TGT%DIM2 = SRC%DIM2
      TGT%MAXDIM2 = SRC%MAXDIM2
      TGT%DIMDISC = SRC%DIMDISC
      TGT%STATUS = SRC%STATUS
      TGT%TYPR = SRC%TYPR
      TGT%TYPI = SRC%TYPI
!!!           DOUBLE PRECISION, POINTER,DIMENSION(:)::R
      NULLIFY( TGT%R )
      IF ( ASSOCIATED( SRC%R ) ) THEN
         PRINT *,'AD_DEEP_COPY_BIEF_OBJ  VECTOR COMPONENT R ',
     $        'ASSOCIATED :: ', TGT%NAME, TGT%TYPE, TGT%FATHER,
     $        ' SIZE ::: ', SIZE(SRC%R)
         ALLOCATE( TGT%R( SIZE(SRC%R) ) )
         TGT%R = SRC%R
         IF ( 1 .EQ. RECLVL ) THEN
            r1 = SUM(ABS(TGT%R))
            r2 = SUM(ABS(SRC%R))
            r3 = SUM(ABS(TGT%R-SRC%R))
         ELSE
            i1 = 1 !! SIZE(SRC%R)-999
            i2 = 1000 !! SIZE(SRC%R)
            r1 = SUM(ABS(TGT%R(i1:i2)))
            r2 = SUM(ABS(SRC%R(i1:i2)))
            r3 = SUM(ABS(TGT%R(i1:i2)-SRC%R(i1:i2)))
         END IF
         PRINT *,'AD_DEEP_COPY_BIEF_OBJ  VECTOR COMPONENT R ',
     $        ' T ', r1,  ' S ', r2, ' DIFF ', r3
      END IF
!      TGT%R = AD_DEEP_COPY_REAL_ARRAY( SRC%R, SRC%NAME//"%R", TGT )
!!!           INTEGER, POINTER,DIMENSION(:)::I
      NULLIFY( TGT%I )
      IF ( ASSOCIATED( SRC%I ) ) THEN
         PRINT *,'AD_DEEP_COPY_BIEF_OBJ  VECTOR COMPONENT I ',
     $        'ASSOCIATED :: ', TGT%NAME, TGT%TYPE, TGT%FATHER,
     $        ' SIZE ::: ', SIZE(SRC%I)
         ALLOCATE( TGT%I( SIZE(SRC%I) ) )
         TGT%I = SRC%I
         IF ( 1 .EQ. RECLVL ) THEN
            i1 = SUM(ABS(TGT%I))
            i2 = SUM(ABS(SRC%I))
            i3 = SUM(ABS(TGT%I-SRC%I))
         ELSE
            i1 = SUM(ABS(TGT%I(1:1000)))
            i2 = SUM(ABS(SRC%I(1:1000)))
            i3 = SUM(ABS(TGT%I(1:1000)-SRC%I(1:1000)))
         END IF
         PRINT *,'AD_DEEP_COPY_BIEF_OBJ  VECTOR COMPONENT I ',
     $        ' T ', i1,  ' S ', i2, ' DIFF ', i3
      END IF
!
!       FOR MATRICES
!
      TGT%STO = SRC%STO
      TGT%STOX = SRC%STOX
      TGT%ELMLIN = SRC%ELMLIN
      TGT%ELMCOL = SRC%ELMCOL
      TGT%TYPDIA = SRC%TYPDIA
      TGT%TYPEXT = SRC%TYPEXT
!!!   TYPE(BIEF_OBJ), POINTER :: D
      NULLIFY( TGT%D )
      i1 = -1
      IF ( 3 .EQ. SRC%TYPE ) THEN
         IF ( ASSOCIATED( SRC%D ) ) THEN
            PRINT *,'AD_DEEP_COPY_BIEF_OBJ  MATRIX DIAGONAL ',
     $           ' DT ', SRC%TYPDIA,  ' SD ', SIZE(SRC%D%R) 
            i1 = SIZE(SRC%D%R)
            ALLOCATE(TGT%D)
            CALL AD_DEEP_COPY_BIEF_OBJ( SRC%D, TGT%D, RECLVL+1 )
         END IF
      END IF
!!!   TYPE(BIEF_OBJ), POINTER :: X
      NULLIFY( TGT%X )
      i2 = -1
      IF ( 3 .EQ. SRC%TYPE ) THEN
         IF ( ASSOCIATED( SRC%X ) ) THEN
            PRINT *,'AD_DEEP_COPY_BIEF_OBJ  MATRIX DIAGONAL ',
     $           ' ODT ', SRC%TYPEXT,  ' SOD ', SIZE(SRC%X%R)
            i2 = SIZE(SRC%X%R)
            ALLOCATE(TGT%X)
            CALL AD_DEEP_COPY_BIEF_OBJ( SRC%X, TGT%X, RECLVL+1  )
         END IF
      END IF
      IF ( i1 .GT. 0 .AND. i2 .GT. 0 ) 
     $     PRINT *,'AD_DEEP_COPY_BIEF_OBJ  MATRIX RATIO OD/D  ',
     $          REAL(i2)/ REAL(i1)
      TGT%PRO = SRC%PRO
!
!       FOR BLOCKS
!
      TGT%N = SRC%N
      TGT%MAXBLOCK = SRC%MAXBLOCK
!!!           TYPE(POINTER_TO_BIEF_OBJ), POINTER, DIMENSION(:) :: ADR
      IF ( ASSOCIATED( SRC%ADR ) ) THEN
         ALLOCATE( TGT%ADR( TGT%MAXBLOCK ) )
         DO I = 1, TGT%N
            ALLOCATE( TGT%ADR(I)%P )
            CALL AD_DEEP_COPY_BIEF_OBJ( SRC%ADR(I)%P, TGT%ADR(I)%P,
     $           RECLVL+1  )
         END DO
         DO I = TGT%N+1, TGT%MAXBLOCK   
            NULLIFY( TGT%ADR(I)%P )
         END DO
      END IF

      END SUBROUTINE AD_DEEP_COPY_BIEF_OBJ
#endif COMPAD_DCO_T1S

!
!
!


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
!     LOCAL BIEF_OBJ
!
      TYPE(BIEF_OBJ)                :: A1, B1, X1
!      INTEGER
!
!   JR:   factor for TEST
      DOUBLE PRECISION, PARAMETER   :: FCT = 1.D0/3.D0
!
!      LOGICAL
!
!      INTRINSIC
!
!      TYPE(BIEF_OBJ), POINTER ::
!
!-----------------------------------------------------------------------
!
!  CREATE DEEP COPIES OF REQUIRED BIEF_OBJ
!
      IF (AD_SYMBLINSOLV ) THEN
         PRINT *,' HI THERE'
      END IF
      
!!#ifndef COMPAD_DCO_T1S
#ifdef COMPAD_DCO_ADSOLVE
      CALL AD_DEEP_COPY_BIEF_OBJ( X, X1, 1 )
      CALL AD_DEEP_COPY_BIEF_OBJ( A, A1, 1 )
      CALL AD_DEEP_COPY_BIEF_OBJ( B, B1, 1 )
#endif COMPAD_DCO_T1S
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
!!#ifndef COMPAD_DCO_T1S
#ifdef COMPAD_DCO_ADSOLVE
!-----------------------------------------------------------------------
!
!     1.- TRANSFER TANGENTS FROM INPUTS TO TEMPORARY STRUCTURES
!
!     1a. copy system matrix
!      CALL OM( 'M=TN   ' , A1 , A, ????,  1.D0, MESH )
      CALL OM( 'M=N     ' , M=A1 , N=A, D=X1, C=1.D0, MESH=MESH )
!
!     1b. copy initial solution
      CALL OS( 'X=Y     ' , X=X1 , Y=X )
!     1c. copy and multiply RHS by 3
      CALL OS( 'X=CY     ' , X=B1 , Y=B, C=FCT )

!
!-----------------------------------------------------------------------
#endif COMPAD_DCO_T1S
!
!     2. SOLVE ORIGINAL SYSTEM
!
      CALL SOLVE(X,A,B,TB,CFG,INFOGR,MESH,AUX)

c$$$      CALL SOLVE(X1,A1,B1,TB,CFG,INFOGR,MESH,AUX)
c$$$
c$$$      CALL OS( 'X=Y     ' , X=X , Y=X1 )
c$$$      CALL OS( 'X=Y     ' , X=B , Y=B1 )
c$$$      CALL OM( 'M=N     ' , M=A , N=A1, D=X1, C=1.D0, MESH=MESH )

!!#ifndef COMPAD_DCO_T1S
#ifdef COMPAD_DCO_ADSOLVE
!
!-----------------------------------------------------------------------
!
!     3. SOLVE TANGENT SYSTEM
!
      CALL SOLVE(X1,A1,B1,TB,CFG,INFOGR,MESH,AUX)
!
!-----------------------------------------------------------------------
!
!     4. CHECK SOLUTIONS
!
!     4a. scale second solution back to original right hand side
      CALL OS( 'X=CX    ' , X=X1 , C=1.D0/FCT )
!     4b. compute difference between solutions
      CALL OS( 'X=X-Y   ' , X=X1 , Y=X )
!     4c. print norm of differences
      
      PRINT *,'AD_SOLVE_TEST   NORM DIFF :: ', SQRT(DOTS(X1,X1))
!
!-----------------------------------------------------------------------
!
#endif COMPAD_DCO_T1S
      RETURN

      END
