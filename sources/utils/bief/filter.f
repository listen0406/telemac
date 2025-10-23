!> @brief FILTERS A VECTOR USING A MATRIX.
!!        FOR EXAMPLE, THE USE OF A MASS MATRIX YIELDS
!!        SMOOTHING.
!!
!! @note IF BLDMAT=.FALSE. MATRIX A IS GIVEN, IT IS NOT RE-BUILT.
!!
!! @param[in,out] VEC    VECTOR TO BE FILTERED
!! @param[in]     BLDMAT IF YES : MATRIX BUILT ACCORDING TO FORMUL
!! @param[in,out] T1     WORK ARRAY
!! @param[in,out] T2     WORK ARRAY. MATRIX A LUMPED AT THE END
!! @param[in,out] A      MATRIX (GIVEN OR BUILT DEPENDING ON BLDMAT)
!! @param[in]     FORMUL FORMULA DESCRIBING THE MATRIX (AS IN MATRIX)
!! @param[in]     XMUL   MULTIPLICATION FACTOR
!!                       NO INFLUENCE EXCEPT ON T2.
!! @param[in]     F      FUNCTION THAT MAY BE USED FOR BUILDING A
!! @param[in]     G      FUNCTION THAT MAY BE USED FOR BUILDING A
!! @param[in]     H      FUNCTION THAT MAY BE USED FOR BUILDING A
!! @param[in]     U      FUNCTION THAT MAY BE USED FOR BUILDING A
!! @param[in]     V      FUNCTION THAT MAY BE USED FOR BUILDING A
!! @param[in]     W      FUNCTION THAT MAY BE USED FOR BUILDING A
!! @param[in,out] MESH
!! @param[in]     MSK    IF YES, THERE IS MASKED ELEMENTS
!! @param[in]     MASKEL MASKING OF ELEMENTS
!!                       =1. : NORMAL   =0. : MASKED ELEMENT
!! @param[in]     N      FILTERING WILL BE DONE N TIMES
      SUBROUTINE FILTER
     &(VEC,BLDMAT,T1,T2,
     & A,FORMUL,
     & XMUL,F,G,H,U,V,W,
     & MESH,MSK,MASKEL,N)
!
      USE BIEF, EX_FILTER => FILTER
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)           :: N
      DOUBLE PRECISION, INTENT(IN)  :: XMUL
      LOGICAL, INTENT(IN)           :: BLDMAT,MSK
      CHARACTER(LEN=16), INTENT(IN) :: FORMUL
      TYPE(BIEF_MESH), INTENT(INOUT):: MESH
      TYPE(BIEF_OBJ), INTENT(INOUT) :: VEC,A,T1,T2
      TYPE(BIEF_OBJ), INTENT(IN)    :: F,G,H,U,V,W,MASKEL
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
!
      DOUBLE PRECISION C
!
!-----------------------------------------------------------------------
!
      DO I=1,N
!
!  COMPUTES THE MATRIX ACCORDING TO THE GIVEN FORMULATION (OPTIONAL)
!
      IF(BLDMAT.AND.I.EQ.1) THEN
!
          CALL MATRIX(A,'M=N     ',FORMUL,VEC%ELM,VEC%ELM,
     &                XMUL,F,G,H,U,V,W,MESH,MSK,MASKEL)
!
      ENDIF
!
!-----------------------------------------------------------------------
!
!  COMPUTES THE PRODUCT A * VEC (WITH ASSEMBLY)
!
      CALL MATVEC( 'X=AY    ',T1,A,VEC,C,MESH)
      IF(NCSIZE.GT.1) CALL PARCOM(T1,2,MESH)
!
!-----------------------------------------------------------------------
!
!  COMPRESSES A ON ITS DIAGONAL
!
      IF(I.EQ.1) THEN
        CALL LUMP(T2,A,MESH,XMUL)
        IF(NCSIZE.GT.1) CALL PARCOM(T2,2,MESH)
        CALL OS('X=1/Y   ',X=T2,Y=T2,IOPT=2,INFINI=0.D0,ZERO=1.D-20)
      ENDIF
!
!-----------------------------------------------------------------------
!
!  COMPUTES F = A * F / (ASSEMBLED A)
!
!  CHECKS DIVISIONS BY 0 CAUSED BY EXTERNAL POINTS IN
!  THE LEONARD FORMAT, WHICH CAN HAVE 0 VALUES
!
      CALL OS('X=YZ    ',X=VEC,Y=T1,Z=T2)
!
!-----------------------------------------------------------------------
!
      ENDDO ! I
!
!-----------------------------------------------------------------------
!
      RETURN
      END
