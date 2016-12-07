!                    *******************
                     RECURSIVE SUBROUTINE AD_SOLVE_T1X_SET_BIEF_OBJ
!                    *******************
!
     &( TGT, TWHAT, SRC, SWHAT, RECLVL )
!
!  Assumption:  TGT is allocated properly to SRC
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
      TYPE(BIEF_OBJ), INTENT(IN)      :: SRC
      INTEGER       , INTENT(IN)      :: TWHAT, SWHAT, RECLVL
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
         PRINT *,'AD_SOLVE_T1X_SET_BIEF_OBJ  VECTOR COMPONENT R ',
     $        'ASSOCIATED :: ', TGT%NAME, TGT%TYPE, TGT%FATHER,
     $        ' SIZE ::: ', SIZE(TGT%R), ' TWHAT :: ', TWHAT,
     $        ' SWHAT :: ', TWHAT
         IF ( SWHAT .EQ. 0 ) THEN
            CALL DCO_T1S_SET( TGT%R, DCO_T1S_GET_VALUE(SRC%R), TWHAT)
         ELSEIF ( SWHAT .EQ. 1 ) THEN
            CALL DCO_T1S_SET( TGT%R, DCO_T1S_GET_DERIVATIVE(SRC%R), TWHAT)
         END IF
      END IF
!
!       FOR MATRICES
!
!!!   TYPE(BIEF_OBJ), POINTER :: D
      IF ( 3 .EQ. TGT%TYPE ) THEN
         IF ( ASSOCIATED( TGT%D ) ) THEN
            PRINT *,'AD_SOLVE_T1X_SET_BIEF_OBJ  MATRIX DIAGONAL ',
     $           ' DT ', TGT%TYPDIA,  ' SD ', SIZE(TGT%D%R) 
            CALL AD_SOLVE_T1X_SET_BIEF_OBJ( TGT%D, TWHAT, SRC%D, SWHAT,
     $           RECLVL+1 )
         END IF
      END IF
!!!   TYPE(BIEF_OBJ), POINTER :: X
      IF ( 3 .EQ. TGT%TYPE ) THEN
         IF ( ASSOCIATED( TGT%X ) ) THEN
            PRINT *,'AD_SOLVE_T1X_SET_BIEF_OBJ  MATRIX DIAGONAL ',
     $           ' ODT ', TGT%TYPEXT,  ' SOD ', SIZE(TGT%X%R)
            CALL AD_SOLVE_T1X_SET_BIEF_OBJ( TGT%X, TWHAT, SRC%X, SWHAT,
     $           RECLVL+1  )
         END IF
      END IF
!
!       FOR BLOCKS
!
!!!           TYPE(POINTER_TO_BIEF_OBJ), POINTER, DIMENSION(:) :: ADR
      IF ( ASSOCIATED( TGT%ADR ) ) THEN
         DO I = 1, TGT%N
            CALL AD_SOLVE_T1X_SET_BIEF_OBJ( TGT%ADR(I)%P, TWHAT, 
     $           SRC%ADR(I)%P, SWHAT, RECLVL+1  )
         END DO
!         DO I = TGT%N+1, TGT%MAXBLOCK   
!            NULLIFY( TGT%ADR(I)%P )
!         END DO
      END IF

      END SUBROUTINE AD_SOLVE_T1X_SET_BIEF_OBJ
