!                    *******************
                     RECURSIVE SUBROUTINE AD_SOLVE_T1X_SET_INT_BIEF_OBJ
!                    *******************
!
     &( TGT, WHAT, VAL, RECLVL )
!
!  Assumption:  TGT is allocated properly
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
      TYPE(BIEF_OBJ), INTENT(INOUT)   :: TGT
!      DOUBLE PRECISION, INTENT(IN)    :: VAL
      INTEGER         , INTENT(IN)    :: VAL
      INTEGER       , INTENT(IN)      :: WHAT, RECLVL
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     LOCAL VARS
!
      DOUBLE PRECISION  :: r1, r2, r3
      INTEGER           :: i1, i2, i3, i

!
!       FOR VECTORS
!
      IF ( ASSOCIATED( TGT%R ) ) THEN
         PRINT *,'AD_SOLVE_T1X_SET_INT_BIEF_OBJ  VECTOR COMPONENT R ',
     $        'ASSOCIATED :: ', TGT%NAME, TGT%TYPE, TGT%FATHER,
     $        ' SIZE ::: ', SIZE(TGT%R), ' WHAT :: ', WHAT
         CALL DCO_T1S_SET( TGT%R, VAL, WHAT)
      END IF
!
!       FOR MATRICES
!
!!!   TYPE(BIEF_OBJ), POINTER :: D
      IF ( 3 .EQ. TGT%TYPE ) THEN
         IF ( ASSOCIATED( TGT%D ) ) THEN
            PRINT *,'AD_SOLVE_T1X_SET_INT_BIEF_OBJ  MATRIX DIAGONAL ',
     $           ' DT ', TGT%TYPDIA,  ' SD ', SIZE(TGT%D%R) 
            CALL AD_SOLVE_T1X_SET_INT_BIEF_OBJ(TGT%D, WHAT,VAL,RECLVL+1)
         END IF
      END IF
!!!   TYPE(BIEF_OBJ), POINTER :: X
      IF ( 3 .EQ. TGT%TYPE ) THEN
         IF ( ASSOCIATED( TGT%X ) ) THEN
            PRINT *,'AD_SOLVE_T1X_SET_INT_BIEF_OBJ  MATRIX DIAGONAL ',
     $           ' ODT ', TGT%TYPEXT,  ' SOD ', SIZE(TGT%X%R)
            CALL AD_SOLVE_T1X_SET_INT_BIEF_OBJ(TGT%X,WHAT,VAL,RECLVL+1)
         END IF
      END IF
!
!       FOR BLOCKS
!
!!!           TYPE(POINTER_TO_BIEF_OBJ), POINTER, DIMENSION(:) :: ADR
      IF ( ASSOCIATED( TGT%ADR ) ) THEN
         DO I = 1, TGT%N
            CALL AD_SOLVE_T1X_SET_INT_BIEF_OBJ( TGT%ADR(I)%P,
     $           WHAT, VAL, RECLVL+1  )
         END DO
!         DO I = TGT%N+1, TGT%MAXBLOCK   
!            NULLIFY( TGT%ADR(I)%P )
!         END DO
      END IF

      END SUBROUTINE AD_SOLVE_T1X_SET_INT_BIEF_OBJ
