!                    *******************
                     RECURSIVE SUBROUTINE AD_SOLVE_DEEP_COPY_BIEF_OBJ
!                    *******************
!
     &( TGT, SRC, RECLVL )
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
      TYPE(BIEF_OBJ), INTENT(OUT)   :: TGT
      TYPE(BIEF_OBJ), INTENT(IN)    :: SRC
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
c$$$      PRINT *,'AD_SOLVE_DEEP_COPY_BIEF_OBJ  :: ', 
c$$$     $     TGT%NAME, TGT%TYPE, TGT%FATHER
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
c$$$         PRINT *,' AD_SOLVE_DEEP_COPY_BIEF_OBJ  VECTOR COMPONENT R ',
c$$$     $        'ASSOCIATED :: ', TGT%NAME, TGT%TYPE, TGT%FATHER,
c$$$     $        ' SIZE ::: ', SIZE(SRC%R)
         ALLOCATE( TGT%R( SIZE(SRC%R) ) )
         TGT%R = SRC%R
c$$$         IF ( 1 .EQ. RECLVL ) THEN
c$$$            r1 = SUM(ABS(TGT%R))
c$$$            r2 = SUM(ABS(SRC%R))
c$$$            r3 = SUM(ABS(TGT%R-SRC%R))
c$$$         ELSE
c$$$            i1 = 1 !! SIZE(SRC%R)-999
c$$$            i2 = 1000 !! SIZE(SRC%R)
c$$$            r1 = SUM(ABS(TGT%R(i1:i2)))
c$$$            r2 = SUM(ABS(SRC%R(i1:i2)))
c$$$            r3 = SUM(ABS(TGT%R(i1:i2)-SRC%R(i1:i2)))
c$$$         END IF
c$$$         PRINT *,' AD_SOLVE_DEEP_COPY_BIEF_OBJ  VECTOR COMPONENT R ',
c$$$     $        ' T ', r1,  ' S ', r2, ' DIFF ', r3
      END IF
!      TGT%R =  AD_SOLVE_DEEP_COPY_REAL_ARRAY( SRC%R, SRC%NAME//"%R", TGT )
!!!           INTEGER, POINTER,DIMENSION(:)::I
      NULLIFY( TGT%I )
      IF ( ASSOCIATED( SRC%I ) ) THEN
c$$$         PRINT *,' AD_SOLVE_DEEP_COPY_BIEF_OBJ  VECTOR COMPONENT I ',
c$$$     $        'ASSOCIATED :: ', TGT%NAME, TGT%TYPE, TGT%FATHER,
c$$$     $        ' SIZE ::: ', SIZE(SRC%I)
         ALLOCATE( TGT%I( SIZE(SRC%I) ) )
         TGT%I = SRC%I
c$$$         IF ( 1 .EQ. RECLVL ) THEN
c$$$            i1 = SUM(ABS(TGT%I))
c$$$            i2 = SUM(ABS(SRC%I))
c$$$            i3 = SUM(ABS(TGT%I-SRC%I))
c$$$         ELSE
c$$$            i1 = SUM(ABS(TGT%I(1:1000)))
c$$$            i2 = SUM(ABS(SRC%I(1:1000)))
c$$$            i3 = SUM(ABS(TGT%I(1:1000)-SRC%I(1:1000)))
c$$$         END IF
c$$$         PRINT *,' AD_SOLVE_DEEP_COPY_BIEF_OBJ  VECTOR COMPONENT I ',
c$$$     $        ' T ', i1,  ' S ', i2, ' DIFF ', i3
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
c$$$            PRINT *,' AD_SOLVE_DEEP_COPY_BIEF_OBJ  MATRIX DIAGONAL ',
c$$$     $           ' DT ', SRC%TYPDIA,  ' SD ', SIZE(SRC%D%R) 
            i1 = SIZE(SRC%D%R)
            ALLOCATE(TGT%D)
            CALL  AD_SOLVE_DEEP_COPY_BIEF_OBJ( TGT%D, SRC%D, RECLVL+1 )
         END IF
      END IF
!!!   TYPE(BIEF_OBJ), POINTER :: X
      NULLIFY( TGT%X )
      i2 = -1
      IF ( 3 .EQ. SRC%TYPE ) THEN
         IF ( ASSOCIATED( SRC%X ) ) THEN
c$$$            PRINT *,' AD_SOLVE_DEEP_COPY_BIEF_OBJ  MATRIX DIAGONAL ',
c$$$     $           ' ODT ', SRC%TYPEXT,  ' SOD ', SIZE(SRC%X%R)
            i2 = SIZE(SRC%X%R)
            ALLOCATE(TGT%X)
            CALL  AD_SOLVE_DEEP_COPY_BIEF_OBJ( TGT%X, SRC%X, RECLVL+1  )
         END IF
      END IF
c$$$      IF ( i1 .GT. 0 .AND. i2 .GT. 0 ) 
c$$$     $     PRINT *,' AD_SOLVE_DEEP_COPY_BIEF_OBJ  MATRIX RATIO OD/D  ',
c$$$     $          REAL(i2)/ REAL(i1)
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
            CALL  AD_SOLVE_DEEP_COPY_BIEF_OBJ(TGT%ADR(I)%P,SRC%ADR(I)%P,
     $           RECLVL+1  )
         END DO
         DO I = TGT%N+1, TGT%MAXBLOCK   
            NULLIFY( TGT%ADR(I)%P )
         END DO
      END IF

      END SUBROUTINE  AD_SOLVE_DEEP_COPY_BIEF_OBJ
