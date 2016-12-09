!                    *******************
                     RECURSIVE SUBROUTINE AD_DIFF_INT_PRINT_BIEF_OBJ
!                    *******************
!
     &( TGTA,WHTA, PVAL, SCNT, RECLVL, MSG, FIL )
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
      TYPE(BIEF_OBJ), INTENT(IN)    :: TGTA
      INTEGER       , INTENT(IN)    :: WHTA, PVAL, SCNT, RECLVL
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
      DOUBLE PRECISION, DIMENSION(:), ALLOCATABLE :: TMPA, TMPB
      LOGICAL                       :: DIFF
!
#ifdef AD_BIEF_OBJ_DIFF_PRINT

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
     $        SCNT, '::', CNT,'  ==='
!        IF ( PRESENT(MSG) )  THEN
            WRITE(LLU,*)'  AD_DIFF_INT_PRINT_BIEF_OBJ  :: ', MSG
            WRITE(LLU,*)'    COMPARING :: ', TGTA%NAME,'  with value ',
     $           PVAL, '  what: ', WHTA
!        ELSE
!           WRITE(LLU,*)'  AD_DIFF_INT_PRINT_BIEF_OBJ'
!        END IF
         WRITE(LLU,*)'======================================='
      END IF
!
!       HEADER COMMON TO ALL OBJECTS
!
      WRITE(LLU,*) SPC,'(G) TGTA','  KEY ',TGTA%KEY,' TYPE ',TGTA%TYPE,
     $     ' FATHER::',TGTA%FATHER,'::   NAME::',TGTA%NAME,'::'
    
!
!       FOR VECTORS
!
      WRITE(LLU,*) SPC,'(V) TGTA ','  NAT', TGTA%NAT, '   ELM',TGTA%ELM,
     $     '  DIM1',TGTA%DIM1, '  MAXDIM1', TGTA%MAXDIM1, 
     $     '  DIM2', TGTA%DIM2,'  MAXDIM2', TGTA%MAXDIM2, 
     $     '  DIMDISC', TGTA%DIMDISC, '  STATUS ', TGTA%STATUS
C     $     '  TYPR', TGTA%TYPR, '  TYPI', TGTA%TYPI
      IF ( ASSOCIATED(TGTA%R) .AND. 2 == TGTA%TYPE) THEN
#ifndef  COMPAD_DCO_T1S         
         DO I=1,SIZE(TGTA%R)
            IF ( TGTA%R(I) .NE. PVAL )
     $           WRITE(LLU,*) SPC,'  (V)',I,'(',MSG,',',SCNT,')',
     $              ' BIEFDIFF VALUE:', 
     $           TGTA%R(I), '  <--> ', PVAL
         END DO 
#else
         ALLOCATE( TMPA(SIZE(TGTA%R)) )
         CALL DCO_T1S_GET( TGTA%R, TMPA, 1 )
         DO I=1,SIZE(TGTA%R)
            IF ( WHTA .EQ. 0  )  THEN
               IF ( TGTA%R(I) .NE. PVAL )
     $              WRITE(LLU,*) SPC,'  (V)',I,'(',MSG,',',SCNT,')',
     $              ' BIEFDIFF VAL/PVAL :', 
     $                TGTA%R(I), '  <--> ',  PVAL
            ELSEIF ( WHTA .EQ. 1 )  THEN
               IF ( TMPA(I) .NE. PVAL )
     $              WRITE(LLU,*) SPC,'  (V)',I,'(',MSG,',',SCNT,')',
     $              ' BIEFDIFF T1S/PVAL :', 
     $                TMPA(I), '  <--> ',  PVAL
            ELSE
               IF ( TGTA%R(I) .NE. PVAL )
     $              WRITE(LLU,*) SPC,'  (V)',I,'(',MSG,',',SCNT,')',
     $              ' BIEFDIFF VAL/PVAL :', 
     $                TGTA%R(I), '  <--> ',  PVAL
            END IF
         END DO 
         DEALLOCATE(TMPA)
#endif
!         WRITE(LLU,*) TGTA%R
      END IF
!
!       FOR MATRICES
!
      WRITE(LLU,*) SPC,'(M)  TGTA','  STO', TGTA%STO,'  STOX', TGTA%STOX,
     $     '  ELMLIN', TGTA%ELMLIN,'  ELMCOL', TGTA%ELMCOL
C     $     '  TYPDIA', TGTA%TYPDIA,'  TYPEXT', TGTA%TYPEXT
      IF ( 3 == TGTA%TYPE) THEN
         IF ( ASSOCIATED(TGTA%D) ) THEN
            CALL  AD_DIFF_INT_PRINT_BIEF_OBJ( 
     $           TGTA%D,WHTA, PVAL, SCNT, RECLVL+1,MSG,FIL )
         END IF
         IF ( ASSOCIATED(TGTA%X) ) THEN
            CALL  AD_DIFF_INT_PRINT_BIEF_OBJ( 
     $           TGTA%X,WHTA, PVAL, SCNT, RECLVL+1,MSG,FIL )
         END IF
      END IF
!
!       FOR BLOCKS
!
      WRITE(LLU,*) SPC,'(B)  TGTA','  N', TGTA%N,'  MAX BLOCK', TGTA%MAXBLOCK
      IF ( 4 == TGTA%TYPE) THEN
         IF ( ASSOCIATED(TGTA%ADR) ) THEN
            DO I = 1, TGTA%N
               CALL  AD_DIFF_INT_PRINT_BIEF_OBJ( 
     $              TGTA%ADR(i)%P, PVAL, WHTA,
     $              SCNT, RECLVL+1,MSG,FIL )
            END DO
         END IF
      END IF

      IF ( 1 .EQ. RECLVL ) THEN
         WRITE(LLU,*)'=======================   END   ',
     $        SCNT, '::', CNT,'  ==='
      END IF
!     
#endif AD_BIEF_OBJ_DIFF_PRINT
!
      END SUBROUTINE AD_DIFF_INT_PRINT_BIEF_OBJ
