!                    *******************
                     RECURSIVE SUBROUTINE AD_DIFF_PRINT_BIEF_OBJ
!                    *******************
!
     &( TGTA, WHTA, TGTB, WHTB, SCNT, RECLVL, MSG, FIL )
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
      TYPE(BIEF_OBJ), INTENT(IN)    :: TGTA, TGTB
      INTEGER       , INTENT(IN)    :: WHTA, WHTB, SCNT, RECLVL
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
         WRITE(LLU,*)'========================  START ',
     $        SCNT, '::', CNT,'  ==='
!        IF ( PRESENT(MSG) )  THEN
            WRITE(LLU,*)'  AD_DIFF_PRINT_BIEF_OBJ  :: ', MSG
            WRITE(LLU,*)'    COMPARING :: ', TGTA%NAME, ' with ',
     $           TGTB%NAME, '   what: ', WHTA, WHTB

!        ELSE
!           WRITE(LLU,*)'  AD_DIFF_PRINT_BIEF_OBJ'
!        END IF
         WRITE(LLU,*)'======================================='
      END IF
!
!       HEADER COMMON TO ALL OBJECTS
!
      WRITE(LLU,*) SPC,'(G) TGTA','  KEY ',TGTA%KEY,' TYPE ',TGTA%TYPE,
     $     ' FATHER::',TGTA%FATHER,'::   NAME::',TGTA%NAME,'::'
      WRITE(LLU,*) SPC,'(G) TGTB','  KEY ',TGTB%KEY,' TYPE ',TGTB%TYPE,
     $     ' FATHER::',TGTB%FATHER,'::   NAME::',TGTB%NAME,'::'
      WRITE(LLU,'(1x,A,A)',ADVANCE='NONE') SPC,'(G)    CHECK :::  '
      IF ( TGTA%KEY    .NE. TGTB%KEY   ) 
     $     WRITE(LLU,'(A)',ADVANCE='NONE') 'KEY'
      IF ( TGTA%TYPE   .NE. TGTB%TYPE  ) 
     $     WRITE(LLU,'(A)',ADVANCE='NONE') 'TYPE'
      DIFF = TGTA%KEY .NE. TGTB%KEY
      DIFF = DIFF .AND.  ( TGTA%TYPE   .NE. TGTB%TYPE  ) 
      IF ( DIFF ) WRITE(LLU,*) '  BIEFDIFF'
      WRITE(LLU,*) 

     
!
!       FOR VECTORS
!
      WRITE(LLU,*) SPC,'(V) TGTA ','  NAT', TGTA%NAT, '   ELM',TGTA%ELM,
     $     '  DIM1',TGTA%DIM1, '  MAXDIM1', TGTA%MAXDIM1, 
     $     '  DIM2', TGTA%DIM2,'  MAXDIM2', TGTA%MAXDIM2, 
     $     '  DIMDISC', TGTA%DIMDISC, '  STATUS ', TGTA%STATUS
C     $     '  TYPR', TGTA%TYPR, '  TYPI', TGTA%TYPI
      WRITE(LLU,*) SPC,'(V) TGTB ','  NAT', TGTB%NAT, '   ELM',TGTB%ELM,
     $     '  DIM1',TGTB%DIM1, '  MAXDIM1', TGTB%MAXDIM1, 
     $     '  DIM2', TGTB%DIM2,'  MAXDIM2', TGTB%MAXDIM2, 
     $     '  DIMDISC', TGTB%DIMDISC, '  STATUS ', TGTB%STATUS
C     $     '  TYPR', TGTB%TYPR, '  TYPI', TGTB%TYPI
      WRITE(LLU,'(1x,A,A)',ADVANCE='NONE') SPC,'(V)    CHECK :::  '
      IF ( TGTA%NAT    .NE. TGTB%NAT   ) 
     $     WRITE(LLU,'(A)',ADVANCE='NONE') ' NAT  '
      IF ( TGTA%ELM    .NE. TGTB%ELM   ) 
     $     WRITE(LLU,'(A)',ADVANCE='NONE') ' ELM  '
      IF ( TGTA%DIM1    .NE. TGTB%DIM1   ) 
     $     WRITE(LLU,'(A)',ADVANCE='NONE') ' DIM1  '
      IF ( TGTA%MAXDIM1    .NE. TGTB%MAXDIM1   ) 
     $     WRITE(LLU,'(A)',ADVANCE='NONE') ' MAXDIM1  '
      IF ( TGTA%DIM2    .NE. TGTB%DIM2   ) 
     $     WRITE(LLU,'(A)',ADVANCE='NONE') ' DIM2  '
      IF ( TGTA%MAXDIM2    .NE. TGTB%MAXDIM2   ) 
     $     WRITE(LLU,'(A)',ADVANCE='NONE') ' MAXDIM2  '
      IF ( TGTA%DIMDISC    .NE. TGTB%DIMDISC   ) 
     $     WRITE(LLU,'(A)',ADVANCE='NONE') ' DIMDISC  '
      IF ( TGTA%STATUS    .NE. TGTB%STATUS   ) 
     $     WRITE(LLU,'(A)',ADVANCE='NONE') ' STATUS  '
      IF ( TGTA%TYPR    .NE. TGTB%TYPR   ) 
     $     WRITE(LLU,'(A)',ADVANCE='NONE') ' TYPR  '
      IF ( TGTA%TYPI    .NE. TGTB%TYPI   ) 
     $     WRITE(LLU,'(A)',ADVANCE='NONE') ' TYPI  '
      DIFF = TGTA%ELM .NE. TGTB%ELM
      DIFF = DIFF .AND.  ( TGTA%DIM1  .NE. TGTB%DIM1 ) 
      DIFF = DIFF .AND.  ( TGTA%MAXDIM1 .NE. TGTB%MAXDIM1 ) 
      DIFF = DIFF .AND.  ( TGTA%DIM2  .NE. TGTB%DIM2 ) 
      DIFF = DIFF .AND.  ( TGTA%MAXDIM2 .NE. TGTB%MAXDIM2 ) 
      DIFF = DIFF .AND.  ( TGTA%DIMDISC   .NE. TGTB%DIMDISC  ) 
      DIFF = DIFF .AND.  ( TGTA%STATUS   .NE. TGTB%STATUS  ) 
      DIFF = DIFF .AND.  ( TGTA%TYPR   .NE. TGTB%TYPR  ) 
      DIFF = DIFF .AND.  ( TGTA%TYPI   .NE. TGTB%TYPI  ) 
      IF ( DIFF ) WRITE(LLU,*) '  BIEFDIFF'
      WRITE(LLU,*)

      IF ( ASSOCIATED(TGTA%R) .AND. 2 == TGTA%TYPE) THEN
#ifndef  COMPAD_DCO_T1S         
         DO I=1,SIZE(TGTA%R)
            IF ( TGTA%R(I) .NE. TGTB%R(I) )
     $           WRITE(LLU,*) SPC,'  (V)',I,'(',MSG,',',SCNT,')',
     $              ' BIEFDIFF VALUE:', 
     $           TGTA%R(I), '  <--> ', TGTB%R(I)
         END DO 
#else
         ALLOCATE( TMPA(SIZE(TGTA%R)), TMPB(SIZE(TGTB%R)) )
         CALL DCO_T1S_GET( TGTA%R, TMPA, 1 )
         CALL DCO_T1S_GET( TGTB%R, TMPB, 1 )
         DO I=1,SIZE(TGTA%R)
            IF ( WHTA .EQ. 0 .AND. WHTB .EQ. 0 )  THEN
               IF ( TGTA%R(I) .NE. TGTB%R(I) )
     $              WRITE(LLU,*) SPC,'  (V)',I,'(',MSG,',',SCNT,')',
     $              ' BIEFDIFF VAL/VAL :', 
     $                TGTA%R(I), '  <--> ',  TGTB%R(I)
            ELSEIF ( WHTA .EQ. 0 .AND. WHTB .EQ. 1 )   THEN
               IF ( TGTA%R(I) .NE. TMPB(I) )
     $              WRITE(LLU,*) SPC,'  (V)',I,'(',MSG,',',SCNT,')',
     $              ' BIEFDIFF VAL/T1S :', 
     $                TGTA%R(I), '  <--> ',  TMPB(I)
            ELSEIF ( WHTA .EQ. 1 .AND. WHTB .EQ. 0 )  THEN
               IF ( TMPA(I) .NE. TGTB%R(I) )
     $              WRITE(LLU,*) SPC,'  (V)',I,'(',MSG,',',SCNT,')',
     $              ' BIEFDIFF T1S/VAL :', 
     $                TMPA(I), '  <--> ',  TGTB%R(I)
            ELSEIF ( WHTA .EQ. 1 .AND. WHTB .EQ. 1 )  THEN
               IF ( TMPA(I) .NE. TMPB(I) )
     $              WRITE(LLU,*) SPC,'  (V)',I,'(',MSG,',',SCNT,')',
     $              ' BIEFDIFF T1S/T1S :', 
     $                TMPA(I), '  <--> ',  TGTB%R(I)
            ELSE
               IF ( TGTA%R(I) .NE. TGTB%R(I) )
     $              WRITE(LLU,*) SPC,'  (V)',I,'(',MSG,',',SCNT,')',
     $              ' BIEFDIFF VAL/VAL :', 
     $                TGTA%R(I), '  <--> ',  TGTB%R(I)
               IF ( TMPA(I) .NE. TMPB(I) )
     $           WRITE(LLU,*) SPC,'  (V)',I,'(',MSG,',',SCNT,')',
     $              ' BIEFDIFF T1S   :', 
     $              TMPA(I), '  <--> ',  TMPB(I)
            END IF
         END DO 
         DEALLOCATE(TMPA,TMPB)
#endif
!         WRITE(LLU,*) TGTA%R
      END IF
!
!       FOR MATRICES
!
      WRITE(LLU,*) SPC,'(M)  TGTA','  STO', TGTA%STO,'  STOX', TGTA%STOX,
     $     '  ELMLIN', TGTA%ELMLIN,'  ELMCOL', TGTA%ELMCOL
C     $     '  TYPDIA', TGTA%TYPDIA,'  TYPEXT', TGTA%TYPEXT
      WRITE(LLU,*) SPC,'(M)  TGTB','  STO', TGTB%STO,'  STOX', TGTB%STOX,
     $     '  ELMLIN', TGTB%ELMLIN,'  ELMCOL', TGTB%ELMCOL
C     $     '  TYPDIA', TGTB%TYPDIA,'  TYPEXT', TGTB%TYPEXT
      WRITE(LLU,'(1x,A,A)',ADVANCE='NONE') SPC,'(M)     CHECK  :::  '
      IF ( TGTA%STO    .NE. TGTB%STO   ) 
     $     WRITE(LLU,'(A)',ADVANCE='NONE') ' STO  '
      IF ( TGTA%STOX    .NE. TGTB%STOX   ) 
     $     WRITE(LLU,'(A)',ADVANCE='NONE') ' STOX  '
      IF ( TGTA%ELMLIN    .NE. TGTB%ELMLIN   ) 
     $     WRITE(LLU,'(A)',ADVANCE='NONE') ' ELMLIN  '
      IF ( TGTA%ELMCOL    .NE. TGTB%ELMCOL   ) 
     $     WRITE(LLU,'(A)',ADVANCE='NONE') ' ELMCOL  '
      IF ( TGTA%TYPDIA    .NE. TGTB%TYPDIA   ) 
     $     WRITE(LLU,'(A)',ADVANCE='NONE') ' TYPDIA  '
      IF ( TGTA%TYPEXT    .NE. TGTB%TYPEXT   ) 
     $     WRITE(LLU,'(A)',ADVANCE='NONE') ' TYPEXT  '
      WRITE(LLU,*)
      DIFF = TGTA%STO .NE. TGTB%STO
      DIFF = DIFF .AND.  ( TGTA%STOX  .NE. TGTB%STOX ) 
      DIFF = DIFF .AND.  ( TGTA%ELMLIN.NE. TGTB%ELMLIN)
      DIFF = DIFF .AND.  ( TGTA%ELMCOL.NE. TGTB%ELMCOL) 
      DIFF = DIFF .AND.  ( TGTA%DIM2  .NE. TGTB%DIM2 ) 
      DIFF = DIFF .AND.  ( TGTA%TYPDIA.NE. TGTB%TYPDIA) 
      DIFF = DIFF .AND.  ( TGTA%TYPEXT.NE. TGTB%TYPEXT ) 
      IF ( DIFF ) WRITE(LLU,*) '  BIEFDIFF'
      IF ( 3 == TGTA%TYPE) THEN
         IF ( ASSOCIATED(TGTA%D) ) THEN
            WRITE(LLU,*) SPC,'(M)  DIFFING NOW    TGTA%D  TGTB%D'
            CALL  AD_DIFF_PRINT_BIEF_OBJ( 
     $           TGTA%D,WHTA, TGTB%D,WHTB, SCNT, RECLVL+1,MSG,FIL )
         END IF
         IF ( ASSOCIATED(TGTA%X) ) THEN
            WRITE(LLU,*) SPC,'(M)  DIFFING NOW   TGTA%X  TGTB%X'
            CALL  AD_DIFF_PRINT_BIEF_OBJ( 
     $           TGTA%X,WHTA, TGTB%X,WHTB, SCNT, RECLVL+1,MSG,FIL )
         END IF
      END IF
!
!       FOR BLOCKS
!
      WRITE(LLU,*) SPC,'(B)  TGTA','  N', TGTA%N,'  MAX BLOCK', TGTA%MAXBLOCK
      WRITE(LLU,*) SPC,'(B)  TGTB','  N', TGTB%N,'  MAXBLOCK', TGTB%MAXBLOCK
      WRITE(LLU,'(1x,A,A)',ADVANCE='NONE') SPC,'(B)    CHECK  :::  '
      IF ( TGTA%N    .NE. TGTB%N   ) 
     $     WRITE(LLU,'(A)',ADVANCE='NONE') ' N  '
      IF ( TGTA%MAXBLOCK    .NE. TGTB%MAXBLOCK   ) 
     $     WRITE(LLU,'(A)',ADVANCE='NONE') ' MAXBLOCK  '
      DIFF = TGTA%N   .NE. TGTB%N
      DIFF = DIFF .AND.  ( TGTA%MAXBLOCK.NE.TGTB%MAXBLOCK)
      IF ( DIFF ) WRITE(LLU,*) '  BIEFDIFF'
      WRITE(LLU,*)
      IF ( 4 == TGTA%TYPE) THEN
         IF ( ASSOCIATED(TGTA%ADR) ) THEN
            DO I = 1, TGTA%N
               WRITE(LLU,*) SPC,'(M)  DIFFING NOW   BLOCKS ',
     $              'TGTA%ADR(',i,')%P    TGTB%ADR(',i,')%P'
               CALL  AD_DIFF_PRINT_BIEF_OBJ( 
     $              TGTA%ADR(i)%P,WHTA, TGTB%ADR(i)%P, WHTB,
     $              SCNT, RECLVL+1,MSG,FIL)
            END DO
         END IF
      END IF

      IF ( 1 .EQ. RECLVL ) THEN
         WRITE(LLU,*)'=======================   END    ',
     $        SCNT, '::', CNT,'  ==='
      END IF
!
#endif AD_BIEF_OBJ_DIFF_PRINT
!
      END SUBROUTINE AD_DIFF_PRINT_BIEF_OBJ
