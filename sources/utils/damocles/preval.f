!> @brief RETURNS THE COLUMN INDEX OF THE 1ST VALID CHARACTER CAR
!!        IN THE LINE (I.E. NON-WHITE, NON-TABULATION AND NON-COMMENTED
!!        STRING)
!!
!! @note IF CANNOT FIND IT, RETURNS LONGLI + 1
!!
!!       PORTABILITY : IBM,CRAY,HP,SUN
!!
!! @param[in]     CAR1  CARACTERE RECHERCHE DANS LA LIGNE
!! @param[in]     CAR2  CARACTERE RECHERCHE DANS LA LIGNE
!! @param[in]     CAR3  CARACTERE RECHERCHE DANS LA LIGNE
!! @param[in]     ICOL  POSITION COURANTE DU POINTEUR DANS LA LIGNE
!! @param[in]     LIGNE LIGNE EN COURS DE DECODAGE
      INTEGER FUNCTION PREVAL
     &( ICOL , LIGNE , CAR1 , CAR2 , CAR3 )
!
      USE DECLARATIONS_DAMOCLES
      IMPLICIT NONE
!
      INTEGER       ICOL
      CHARACTER(LEN=1)   CAR1,CAR2,CAR3
      CHARACTER(LEN=*) LIGNE
!
!-----------------------------------------------------------------------
!
      INTEGER       I,J
!
!***********************************************************************
!                                    RCS AND SCCS MARKING
!
!***********************************************************************
!
      PREVAL = LONGLI + 1
      I      = ICOL -1
!
100   CONTINUE
      I = I + 1
      IF (LIGNE(I:I).NE.CAR1.AND.LIGNE(I:I).NE.CAR2.AND.
     &    LIGNE(I:I).NE.CAR3) THEN
!-----------------------------------------------------------------------
!       DOES NOT CONSIDER THE COMMENTED LINES:
!
        IF ( I.GE.LONGLI ) GO TO 1000
        IF ( LIGNE(I:I).EQ.'/' ) THEN
          DO J = I+1 , LONGLI
            IF ( LIGNE(J:J).EQ.'/' ) THEN
              I = J
              GO TO 100
            ENDIF
          ENDDO ! J
          GO TO 1000
!--------------------------------------------------------------------
        ELSE
          GO TO 100
        ENDIF
      ELSE
        PREVAL = I
      ENDIF
!
1000  CONTINUE
!
      RETURN
      END
