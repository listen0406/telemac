!     *******************
      RECURSIVE SUBROUTINE AD_PRINT_BIEF_OBJ
!     *******************
!
     &( TGT, SCNT, RECLVL, MSG, FIL )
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
      TYPE(BIEF_OBJ), INTENT(IN)    :: TGT
      INTEGER       , INTENT(IN)    :: SCNT, RECLVL
!      CHARACTER(len=*), OPTIONAL    :: MSG, FIL
      CHARACTER(len=*)              :: MSG, FIL
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     LOCAL VARS
!
      DOUBLE PRECISION              :: r1, r2, r3
      INTEGER                       :: i1, i2, i3, i
      INTEGER                       :: LLU
      INTEGER, SAVE                 :: CNT = 0
      CHARACTER(LEN=2*RECLVL+2)     :: SPC 
      DOUBLE PRECISION, DIMENSION(:), ALLOCATABLE :: TMPA
!
#ifdef AD_BIEF_OBJ_PRINT
!     
      LLU = LU
      SPC = ' '
      DO I=1,RECLVL-1
         SPC = SPC//'  '
      END DO
      IF( 1 == RECLVL ) THEN
         CNT = CNT + 1
         WRITE(LLU,*)
         WRITE(LLU,*)'========================  START  ',
     $        SCNT, '::',CNT,'  ==='
!        IF ( PRESENT(MSG) )  THEN
            WRITE(LLU,*)'  AD_PRINT_BIEF_OBJ  :: ', MSG
!        ELSE
!           WRITE(LLU,*)'  AD_PRINT_BIEF_OBJ'
!        END IF
         WRITE(LLU,*)'======================================='
      END IF
!
!       HEADER COMMON TO ALL OBJECTS
!
      WRITE(LLU,*) SPC,'(G)','  KEY ',TGT%KEY,' TYPE ',TGT%TYPE,
     $     ' FATHER::',TGT%FATHER,'::   NAME::',TGT%NAME,'::'
!
!       FOR VECTORS
!
      WRITE(LLU,*) SPC,'(V)','  NAT', TGT%NAT, '   ELM',TGT%ELM,
     $     '  DIM1',TGT%DIM1, '  MAXDIM1', TGT%MAXDIM1, 
     $     '  DIM2', TGT%DIM2,'  MAXDIM2', TGT%MAXDIM2, 
     $     '  DIMDISC', TGT%DIMDISC, '  STATUS ', TGT%STATUS
C     $     '  TYPR', TGT%TYPR, '  TYPI', TGT%TYPI
      IF ( ASSOCIATED(TGT%R) .AND. 2 == TGT%TYPE) THEN
#ifndef  COMPAD_DCO_T1S         
         DO I=1,SIZE(TGT%R)
            WRITE(LLU,*) SPC,'  (V)',I,':', TGT%R(I)
         END DO 
#else
         ALLOCATE( TMPA(SIZE(TGT%R)))
         CALL DCO_T1S_GET( TGT%R, TMPA, 1 )
         DO I=1,SIZE(TGT%R)
            WRITE(LLU,*) SPC,'  (V)',I,':', TGT%R(I),'  T1S', TMPA(I)
         END DO 
         DEALLOCATE(TMPA)
#endif
!         WRITE(LLU,*) TGT%R
      END IF
!
!       FOR MATRICES
!
      WRITE(LLU,*) SPC,'(M)','  STO', TGT%STO,'  STOX', TGT%STOX,
     $     '  ELMLIN', TGT%ELMLIN,'  ELMCOL', TGT%ELMCOL
C     $     '  TYPDIA', TGT%TYPDIA,'  TYPEXT', TGT%TYPEXT
      IF ( 3 == TGT%TYPE) THEN
         IF ( ASSOCIATED(TGT%D) ) THEN
            CALL  AD_PRINT_BIEF_OBJ( TGT%D, SCNT,RECLVL+1,"","" )
         END IF
         IF ( ASSOCIATED(TGT%X) ) THEN
            CALL  AD_PRINT_BIEF_OBJ( TGT%X, SCNT,RECLVL+1,"","" )
         END IF
      END IF
!
!       FOR BLOCKS
!
      WRITE(LLU,*) SPC,'(B)','  N', TGT%N,'  MAXBLOCK', TGT%MAXBLOCK
      IF ( 4 == TGT%TYPE) THEN
         IF ( ASSOCIATED(TGT%ADR) ) THEN
            DO I = 1, TGT%N
               CALL  AD_PRINT_BIEF_OBJ( TGT%ADR(i)%P, 
     $              SCNT,RECLVL+1,"","" )
            END DO
         END IF
      END IF

      IF ( 1 .EQ. RECLVL ) THEN
         WRITE(LLU,*)'=======================   END   ',
     $        SCNT, '::',CNT,'  ==='
      END IF
!
#endif AD_BIEF_OBJ_PRINT
!
      END SUBROUTINE AD_PRINT_BIEF_OBJ
