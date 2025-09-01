!> @brief MAIN ROUTINE OF THE DAMOCLES LIBRARY
!!        CALLED BY THE DAMOCLES EXECUTABLE (DAMOCLE.F)
!!        CALLED BY THE LNH COMPUTATIONAL CODES.
!!
!! @param[out]    ADRESS TABLEAU DES ADRESSES DES MOTS CLES
!! @param[out]    DIMENS TABLEAU DES DIMENSIONS DES MOTS CLES
!! @param[in]     NMAX   TAILLE MAXIMALE AUTORISEE POUR LES TABLEAUX
!! @param[in]     DOC    LOGIQUE DE DOCUMENTATION DE LA SORTIE
!!                       = VRAI : IMPRIME L'AIDE (FICHIER RESULTAT)
!!                       = FAUX : N'IMPRIME PAS L'AIDE
!! @param[in,out] LLNG   NUMERO DE LA LANGUE DE DECODAGE
!! @param[in]     LLU    NUMERO DE L'UNITE LOGIQUE DES SORTIES
!! @param[out]    MOTINT TABLEAU DES VALEURS ENTIERES
!! @param[in,out] MOTREA TABLEAU DES VALEURS REELLES
!! @param[out]    MOTLOG TABLEAU DES VALEURS LOGIQUES
!! @param[out]    MOTCAR TABLEAU DES VALEURS CARACTERES
!! @param[out]    MOTCLE TABLEAU DES MOTS CLES ACTIFS
!! @param[out]    TROUVE INDICATEUR D'ETAT DES MOTS CLES
!!                       = 0 : AUCUNE VALEUR TROUVEE
!!                       = 1 : VALEUR PAR DEFAUT TROUVEE
!!                       = 2 : VALEUR TROUVEE (FICHIER DE DONNEES)
!!                       = 3 : AUCUNE VALEUR TROUVEE (OPTIONNELLE)
!!                       = 5 : TABLEAU DE MOTS A SUBMIT COMPACTE
!!                       = 6 : MOT CLE A SUBMIT FORCE NON AFFECTE
!!                       = 7 : MOT CLE A SUBMIT FORCE AFFECTE (DICO)
!!                       = 8 : MOT CLE A SUBMIT FORCE AFFECTE (CAS)
!!                       = 9 : FICHIER DICO : SUBMIT + VALEUR LANCEUR
!!                       =10 : FICHIER CAS  : SUBMIT + VALEUR LANCEUR
!! @param[in]     NFICMO NUMERO DE CANAL DU FICHIER DES MOTS-CLES
!! @param[in]     NFICDA NUMERO DE CANAL DU FICHIER DES DONNEES
!! @param[in]     GESTD  LOGIQUE D'APPEL PAR LE GESTIONNAIRE D'ETUDES
      SUBROUTINE DAMOCLES
     &( ADRESS , DIMENS , NMAX   , DOC    , LLNG , LLU ,
     &  MOTINT , MOTREA , MOTLOG , MOTCAR ,
     &  MOTCLE , TROUVE , NFICMO , NFICDA , GESTD  )
!
      USE DECLARATIONS_SPECIAL, ONLY: PATH_LEN
      IMPLICIT NONE
!
      INTEGER            ,INTENT(IN)    :: NMAX,LLU,NFICMO,NFICDA
      INTEGER            ,INTENT(INOUT) :: LLNG
      INTEGER            ,INTENT(OUT)   :: MOTINT(*),ADRESS(4,*)
      INTEGER            ,INTENT(OUT)   :: DIMENS(4,*),TROUVE(4,*)
      LOGICAL            ,INTENT(OUT)   :: MOTLOG(*)
      LOGICAL            ,INTENT(IN)    :: DOC, GESTD
      CHARACTER(LEN=72)  ,INTENT(OUT)   :: MOTCLE(4,*)
      CHARACTER(LEN=PATH_LEN) ,INTENT(OUT)   :: MOTCAR(*)
      DOUBLE PRECISION   ,INTENT(INOUT) :: MOTREA(*)
!
!     AUTOMATIC ARRAYS
!
      INTEGER            :: DEFINT(NMAX),USRINT(NMAX)
      INTEGER            :: SIZE(4,NMAX)
      INTEGER            :: INDIC(4,NMAX)
      LOGICAL            :: DEFLOG(NMAX),USRLOG(NMAX),UTINDX(4,NMAX)
      CHARACTER(LEN=PATH_LEN) :: MOTATT(4,NMAX),DEFATT(NMAX),
     &                           USRATT(NMAX)
      CHARACTER(LEN=PATH_LEN) :: DEFCAR(NMAX),USRCAR(NMAX)
      DOUBLE PRECISION   :: DEFREA(NMAX),USRREA(NMAX)
!
      INTEGER,PARAMETER :: NBLANG = 2
      INTEGER :: RETRY,I
      RETRY = 0
!
!-----------------------------------------------------------------------
!
!     CALLS DAMOC
!
      CALL DAMOC( ADRESS , DIMENS , NMAX   , DOC    , LLNG   , LLU  ,
     &            MOTINT , MOTREA , MOTLOG , MOTCAR , MOTATT ,
     &            DEFINT , DEFREA , DEFLOG , DEFCAR , DEFATT ,
     &            USRINT , USRREA , USRLOG , USRCAR , USRATT ,
     &            MOTCLE , SIZE   , TROUVE , UTINDX , NFICMO , NFICDA ,
     &            INDIC  , GESTD  , NBLANG , RETRY )
!
      IF(RETRY.EQ.1) THEN
        REWIND(NFICMO)
        REWIND(NFICDA)
        DO I=1,10
          WRITE(LLU,*)
          WRITE(LLU,*) 'DAMOCLE: TRYING ANOTHER LANGUAGE'
        ENDDO
        LLNG=3-LLNG
        CALL DAMOC( ADRESS, DIMENS, NMAX   , DOC    , LLNG   , LLU,
     &              MOTINT, MOTREA, MOTLOG , MOTCAR , MOTATT ,
     &              DEFINT, DEFREA, DEFLOG , DEFCAR , DEFATT ,
     &              USRINT, USRREA, USRLOG , USRCAR , USRATT ,
     &              MOTCLE, SIZE  , TROUVE , UTINDX , NFICMO , NFICDA,
     &              INDIC , GESTD , NBLANG , RETRY )
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
