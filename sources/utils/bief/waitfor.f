!> @brief 'FICHIER' IS THE NAME OF A FILE EXPECTED IN THE DIRECTORY.
!!        THIS FILE EXISTS IF THERE IS AN EMPTY FILE CALLED
!!        'YAFICHIER' (NAME OF THE FILE PRECEDED WITH 'YA').
!!        WHEN FILE 'YAFICHIER' EXISTS, IT IS DELETED AND WE EXIT
!!        THE SUBROUTINE.
!!
!! @param[in]     DOSSIER DIRECTORY WHERE IS THE FILE TO BE READ
!! @param[in]     FICHIER FILE TO BE READ
      SUBROUTINE WAITFOR
     & (DOSSIER,FICHIER)
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
      CHARACTER(LEN=PATH_LEN), INTENT(IN) :: DOSSIER
      CHARACTER(LEN=*)  , INTENT(IN) :: FICHIER
!
      CHARACTER(LEN=270) NOMFIC
      LOGICAL OUI
      INTEGER ERR1
!
!     PARAMETER: WAIT TIME
!
      INTEGER, PARAMETER :: LAPS = 3
      INTEGER :: ID
!
!-----------------------------------------------------------------------
!
      INTRINSIC TRIM
!
!-----------------------------------------------------------------------
!
10    CONTINUE
!
      NOMFIC=TRIM(DOSSIER)//'YA'//FICHIER
      INQUIRE(FILE=NOMFIC,EXIST=OUI,ERR=84,IOSTAT=ERR1)
!
!-----------------------------------------------------------------------
!
      IF(OUI) THEN
!
        CALL GET_FREE_ID(ID)
        OPEN(ID,FILE=NOMFIC,
     &          STATUS='OLD',FORM='UNFORMATTED',ERR=85,IOSTAT=ERR1)
        CLOSE(ID,STATUS='DELETE',ERR=86,IOSTAT=ERR1)
!
        GO TO 1000
!
      ELSE
!
        INQUIRE(FILE=TRIM(DOSSIER)//'STOP',EXIST=OUI,ERR=84,IOSTAT=ERR1)
        IF(OUI) THEN
          WRITE(LU,*) 'WAITFOR : PROGRAM STOPPED, WAITING IS USELESS'
          WRITE(LU,*) '          BECAUSE A FILE STOP HAS BEEN CREATED'
          CALL PLANTE(1)
          STOP
        ELSE
          WRITE(LU,*) 'WAITING ',LAPS,' SECONDS'
          CALL ATTEND(LAPS)
        ENDIF
!
        GO TO 10
!
      ENDIF
!
!-----------------------------------------------------------------------
!     ERROR MESSAGES
!-----------------------------------------------------------------------
!
84    CONTINUE
      WRITE(LU,*) 'WAITFOR : ERROR OF COMMAND INQUIRE ON FILE :'
      WRITE(LU,*) '         ',TRIM(DOSSIER)//'YA'//FICHIER
      WRITE(LU,*) '          ERROR NUMBER : ',ERR1
      CALL PLANTE(1)
      STOP
85    CONTINUE
      WRITE(LU,*) 'WAITFOR : ERROR ',ERR1
      WRITE(LU,*) 'WHEN OPENING THE FILE ',NOMFIC
      CALL PLANTE(1)
      STOP
86    CONTINUE
      WRITE(LU,*) 'WAITFOR : ERROR ',ERR1
      WRITE(LU,*) 'WHEN CLOSING THE FILE ',NOMFIC
      CALL PLANTE(1)
      STOP
!
!-----------------------------------------------------------------------
!
1000  CONTINUE
!
!-----------------------------------------------------------------------
!
      RETURN
      END
