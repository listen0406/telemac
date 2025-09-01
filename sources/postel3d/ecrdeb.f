!> @brief OUVERTURE D'UN FICHIER POUR UNE COUPE
!!        ECRITURE DU DEBUT DE L'ENTETE (TITRE,NBV,TEXTE)
!!
!! @param[in,out] CANAL   CANAL DE SORTIE
!! @param[in,out] FFORMAT FORMAT DU FICHIER POUR LES COUPES
!! @param[in]     TITCAS  TITRE LU DANS LE FICHIER DE RESULTATS
!! @param[in]     NBVAR
!! @param[in]     C2DH    INDICATEUR DE LA NATURE DE LA COUPE (H OU V)
!! @param[in]     TEXTLU
!! @param[in]     IC
!! @param[in]     N
      SUBROUTINE ECRDEB
     &(CANAL,FFORMAT,TITCAS,NBVAR,C2DH,TEXTLU,IC,N)
!
      USE BIEF
      USE INTERFACE_HERMES
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER ,INTENT(IN) :: NBVAR
      INTEGER, INTENT(INOUT) :: CANAL
      INTEGER, INTENT(IN) :: IC,N
      LOGICAL, INTENT(IN) :: C2DH
      CHARACTER(LEN=72), INTENT(IN) :: TITCAS
      CHARACTER(LEN=32), INTENT(IN) :: TEXTLU(100)
      CHARACTER(LEN=8), INTENT(INOUT) ::  FFORMAT
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: I
      CHARACTER(LEN=80) TITRE
      CHARACTER(LEN=15)  NOMCOU
!
      CHARACTER(LEN=3) :: EXTEN1
      CHARACTER(LEN=7) :: EXTEN2
      EXTERNAL EXTEN1,EXTEN2
      CHARACTER(LEN=32), ALLOCATABLE :: VAR_NAME(:)
      INTEGER :: IVAR, IERR
!
!-----------------------------------------------------------------------
!
!     OUVERTURE DU FICHIER D'UNE COUPE
!
      IF(C2DH) THEN
        NOMCOU = 'POSHOR_' // EXTEN1(IC) // '     '
      ELSE
        NOMCOU = 'POSVER_' // EXTEN2(IC,N+1)
      ENDIF
!
      CALL OPEN_MESH(FFORMAT,NOMCOU,CANAL,'WRITE    ',IERR)
      CALL CHECK_CALL(IERR,'ECRDEB:OPEN_MESH')
!
!-----------------------------------------------------------------------
!
!  ECRITURE DU TITRE
!
      TITRE = TITCAS // FFORMAT
!
!-----------------------------------------------------------------------
!
!  ECRITURE DU NOMBRE DE VARIABLES EN SORTIE
!
!
      IVAR = 1
!
!-----------------------------------------------------------------------
!
!  ECRITURE DES TEXTES
!
      IF (C2DH) THEN
        ALLOCATE(VAR_NAME(NBVAR+1),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'ECRDEB:VAR_NAME')
!
        IF (LNG.EQ.LNG_FR) VAR_NAME(IVAR) =
     &                        'INDICATEUR DOM.                 '
        IF (LNG.EQ.LNG_EN) VAR_NAME(IVAR) =
     &                        'DOMAIN INDICATOR                '
        IVAR = IVAR + 1
!
      ELSE
        ALLOCATE(VAR_NAME(NBVAR),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'ECRDEB:VAR_NAME')
!
        IF (LNG.EQ.LNG_FR) VAR_NAME(IVAR) =
     &                        'VITESSE UT      M/S             '
        IF (LNG.EQ.LNG_EN) VAR_NAME(IVAR) =
     &                        'VELOCITY UT     M/S             '
        IVAR = IVAR + 1
!
        IF (LNG.EQ.LNG_FR) VAR_NAME(IVAR) =
     &                        'VITESSE W       M/S             '
        IF (LNG.EQ.LNG_EN) VAR_NAME(IVAR) =
     &                        'VELOCITY W      M/S             '
        IVAR = IVAR + 1
!
        IF (LNG.EQ.LNG_FR) VAR_NAME(IVAR) =
     &                        'VITESSE UN      M/S             '
        IF (LNG.EQ.LNG_EN) VAR_NAME(IVAR) =
     &                        'VELOCITY UN     M/S             '
        IVAR = IVAR + 1
!
      ENDIF
!
!     Adding z
      VAR_NAME(IVAR) = TEXTLU(1)
      IVAR = IVAR + 1
      IF (C2DH) THEN
        DO I=2,NBVAR
          VAR_NAME(IVAR) = TEXTLU(I)
          IVAR = IVAR + 1
        ENDDO
      ELSE
        IF (NBVAR.GT.4) THEN
          ! Adding the rest of the variable skipping velocity
          DO I=5,NBVAR
            VAR_NAME(IVAR) = TEXTLU(I)
            IVAR = IVAR + 1
          ENDDO
        ENDIF
      ENDIF
      CALL SET_HEADER(FFORMAT,CANAL,TITRE,IVAR-1,
     &                VAR_NAME(1:IVAR-1),IERR)
      CALL CHECK_CALL(IERR,'ECRDEB:SET_HEADER')
!
!-----------------------------------------------------------------------
!
      RETURN
      END
