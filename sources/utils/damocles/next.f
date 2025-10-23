!> @brief RETURNS THE INDEX OF THE 1ST NON-WHITE, NON-TABULATION
!!        AND NON-COMMENT CHARACTER OF THE LINE, STARTING FROM
!!        COLUMN ICOL.
!!
!! @note IF THERE ARE NONE, SCANS THE NEXT LINE
!!       IF CANNOT FIND ANY, NEXT = LONGLI + 1
!!
!!       PORTABILITY : IBM,CRAY,HP,SUN
!!
!! @param[in,out] ICOL  POSITION COURANTE DU POINTEUR DANS LA LIGNE
!! @param[in,out] LIGNE LIGNE EN COURS DE DECODAGE
      INTEGER FUNCTION NEXT
     &( ICOL , LIGNE )
!
      USE DECLARATIONS_DAMOCLES
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
      INTEGER       ICOL
      CHARACTER(LEN=*) LIGNE*(*)
!
!-----------------------------------------------------------------------
!
      INTEGER       I,J
      CHARACTER(LEN=1)   TABUL
!
!-----------------------------------------------------------------------
!
      INTRINSIC CHAR
!
!***********************************************************************
!                                    RCS AND SCCS MARKING
!
!***********************************************************************
!
      TABUL = CHAR(9)
      NEXT  = LONGLI + 1
      I     = ICOL -1
!
100   CONTINUE
      I = I + 1
!
      IF(I.GT.LONGLI) THEN
99        NLIGN = NLIGN + 1
          READ(NFIC,END=900,ERR=998,FMT='(A)') LIGNE
!         DOES NOT CONSIDER A LINE STARTING WITH '/'
          IF(LIGNE(1:1).EQ.'/') GO TO 99
          I = 0
          GO TO 100
      ENDIF
!
!
! CASE OF A WHITE OR TABULATION CHARACTER
      IF (LIGNE(I:I).EQ.' '.OR.LIGNE(I:I).EQ.TABUL) GOTO 100
!
!-----------------------------------------------------------------------
!
!       DOES NOT CONSIDER THE COMMENTED LINES:
!
!       IF ( LIGNE(I:I).NE.'/'.OR.I.GE.LONGLI ) THEN
        IF (LIGNE(I:I).NE.'/') THEN
          NEXT = I
          GO TO 1000
        ELSE
          DO J = I+1 , LONGLI
            IF ( LIGNE(J:J).EQ.'/' ) THEN
              I = J
              GO TO 100
            ENDIF
          ENDDO ! J
          I = LONGLI
          GO TO 100
        ENDIF
!
!-----------------------------------------------------------------------
!
998   CONTINUE
      WRITE(LU,1999) NFIC,NLIGN
1999  FORMAT(1X,'LOGICAL UNIT ',1I2,'   ERROR LINE ',1I6)
900   CONTINUE
      RETOUR = .TRUE.
!
1000  CONTINUE
!
!-----------------------------------------------------------------------
!
      RETURN
      END
