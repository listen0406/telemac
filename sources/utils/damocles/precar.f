!> @brief RETURNS THE COLUMN INDEX OF THE 1ST CHARACTER CAR
!!        IN THE LINE (EVEN IF IT FOLLOWS '/')
!!
!! @details
!! RETURNS THE MAXIMUM LENGTH OF THE LINE IF THIS CHARACTER
!! IS NOT FOUND.
!! THIS FUNCTION IS USED TO FIND THE END OF A STRING OF
!! CHARACTERS. THIS STRING CAN CONTAIN THE CHARACTER '/',
!! WHICH IS WHY PREVAL IS NOT USED IN THIS CASE (PREVAL
!! SKIPS COMMENTED LINES).
!!
!! @note PORTABILITY : IBM,CRAY,HP,SUN
!!
!! @note OPTIMISED: SENDS CAR1, CAR2, CAR3 IN THE MOST PROBABLE ORDER
!!
!! @param[in]     CAR1  CARACTERE RECHERCHE DANS LA LIGNE
!! @param[in]     CAR2  CARACTERE RECHERCHE DANS LA LIGNE
!! @param[in]     CAR3  CARACTERE RECHERCHE DANS LA LIGNE
!! @param[in]     ICOL  POSITION COURANTE DU POINTEUR DANS LA LIGNE
!! @param[in]     LIGNE LIGNE EN COURS DE DECODAGE
      INTEGER FUNCTION PRECAR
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
      INTEGER       K
!
!***********************************************************************
!                                    RCS AND SCCS MARKING
!
!***********************************************************************
!
      PRECAR = LONGLI
!
      DO K = ICOL,LONGLI
      IF (LIGNE(K:K).EQ.CAR1.OR.LIGNE(K:K).EQ.CAR2.OR.
     &    LIGNE(K:K).EQ.CAR3) THEN
        PRECAR = K
        GO TO 1000
      ENDIF
      ENDDO ! K
!
      PRECAR=LONGLI+1
!
1000  CONTINUE
!
!-----------------------------------------------------------------------
!
      RETURN
      END
