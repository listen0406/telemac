!> @brief READS LANGUAGE AND LOGICAL UNIT OF OUTPUTS IN A FILE WRITTEN
!!        BY PERL OR PYTHON LAUNCHING SCRIPTS
!!
!! @param[in]     CHAINE FULL ADDRESS OF TEMPORARY DIRECTORY
!! @param[in]     NCAR   LENGTH OF STRING CHAINE
      SUBROUTINE READ_CONFIG
     &(CHAINE,NCAR)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=PATH_LEN), INTENT(IN)    :: CHAINE
      INTEGER      , INTENT(IN)    :: NCAR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      LOGICAL YACONFIG
      INTEGER NC
      CHARACTER(LEN=257) CONFIG
      INTEGER ID
!
!-----------------------------------------------------------------------
!
      IF(NCAR.GT.0) THEN
        CONFIG(1:NCAR+6)=CHAINE(1:NCAR) // 'CONFIG'
        NC=NCAR+6
      ELSE
        CONFIG(1:6)='CONFIG'
        NC=6
      ENDIF
!
      YACONFIG=.FALSE.
      INQUIRE(FILE=CONFIG(1:NC),EXIST=YACONFIG)
      IF(YACONFIG) THEN
!
        CALL GET_FREE_ID(ID)
        OPEN(ID,FILE=CONFIG(1:NC), FORM='FORMATTED')
        READ(ID,*) LNG
!
!       DO NOT OVERLOAD LU IN PARALLEL MODE (WINNT)
!       (KEEP THE REDIRECTION ON CHANNEL 95 MADE BY P_INIT)
!       IF(LU.NE.95) READ(ID,*) LU
        CLOSE(ID)
!
      ELSE
!
        WRITE(LU,*) 'READ_CONFIG: FILE CONFIG NOT FOUND: ',
     &              CONFIG(1:NC)
        WRITE(LU,*) 'DEFAULTS VALUES OF LU AND LNG: ',LU,' AND ',LNG
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
