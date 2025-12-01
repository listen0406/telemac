!> @brief FIXE LES NOMS DES TRACEURS (ACTIFS OU PASSIFS)
!!        POUR LA VISUALISATION DANS RUBENS
!!
!! @param[in,out] NOMTAC NOMS DES TRACEURS ACTIFS
!! @param[in,out] NOMTPA NOMS DES TRACEURS PASSIFS
!! @param[in]     NTRAC  NOMBRE DE TRACEURS ACTIFS
!! @param[in]     NTRPA  NOMBRE DE TRACEURS PASSIFS
      SUBROUTINE NOMTRA
     &(NOMTAC,NOMTPA,NTRAC,NTRPA)
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NTRAC,NTRPA
      CHARACTER(LEN=32), INTENT(INOUT) :: NOMTAC(NTRAC),NOMTPA(NTRPA)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
      CHARACTER(LEN=32) TEXTE
!
!-----------------------------------------------------------------------
!
! PAR DEFAUT CETTE ROUTINE DONNE DES NOMS NEUTRES
! (TRACEUR ACTIF XX OU TRACEUR PASSIF XX)
!
! POUR DONNER SES PROPRES NOMS :
! RAJOUTER ENSUITE DES LIGNES DU TYPE DE CELLES
! QUI SONT COMMENTARISEES
!
! ATTENTION : BIEN RESPECTER LA LONGUEUR DE 32 CARACTERES
! (LES 16 PREMIERS POUR LE NOM, LE RESTE POUR L'UNITE)
!
! ********************************
! TRACEURS ACTIFS / ACTIVE TRACERS
! ********************************
!
!  ENGLISH
!
      IF(LNG.EQ.LNG_EN) THEN
!
      DO I=1,NTRAC
        TEXTE = 'ACTIVE TRACER '
        TEXTE = TEXTE(1:14)//CHAR(48+I)//'                 '
        NOMTAC(I) = TEXTE
      ENDDO
!
!  EXAMPLE
!
!      NOMTAC(1)='TEMPERATURE     C               '
!      NOMTAC(2)='SALINITY        G/L             '
!
!-----------------------------------------
!
!  FRANCAIS OU AUTRE
!
      ELSE
!
      DO I=1,NTRAC
        TEXTE = 'TRACEUR ACTIF '
        TEXTE = TEXTE(1:14)//CHAR(48+I)//'                 '
        NOMTAC(I) = TEXTE
      ENDDO
!
!  EXEMPLE
!
!      NOMTAC(1)='TEMPERATURE     C               '
!      NOMTAC(2)='SALINITE        G/L             '
!
!
      ENDIF
!
!-----------------------------------------
!
! **********************************
! TRACEURS PASSIFS / PASSIVE TRACERS
! **********************************
!
!  ENGLISH
!
      IF(LNG.EQ.LNG_EN) THEN
!
      DO I=1,NTRPA
        TEXTE = 'PASSIVE TRACER '
        TEXTE = TEXTE(1:15)//CHAR(48+I)//'                 '
        NOMTPA(I) = TEXTE
      ENDDO
!
!
!  EXAMPLE
!
!      NOMTPA(1)='OXYGEN          G/L             '
!
!-----------------------------------------
!
!  FRANCAIS OU AUTRE
!
      ELSE
!
      DO I=1,NTRPA
        TEXTE = 'TRACEUR PASSIF '
        TEXTE = TEXTE(1:15)//CHAR(48+I)//'                 '
        NOMTPA(I) = TEXTE
      ENDDO
!
!  EXEMPLE
!
!      NOMTPA(1)='OXYGENE         G/L             '
!
!
      ENDIF
!
!-----------------------------------------
!
!
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE
