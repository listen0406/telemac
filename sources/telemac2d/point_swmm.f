!                      *********************
                       SUBROUTINE POINT_SWMM
!                      *********************
!
     *( NOBSCE,FILSWI,FILSWO,FILSWR )
!
!***********************************************************************
!  SWMM V8P5
!***********************************************************************
!
!brief
!+      Memory allocation of all arrays required to couple
!+        TELEMAC and SWMM. It also calls SWMM_OPEN.
!+
!+      SWMM is the open source software from the US-EPA
!+        (Storm Water Management Model), which predicts runoff
!+        quantity and quality from drainage systems
!+      SWMM is written in C++. The TELEMAC module SWMM provides
!+        Fortran interfaces to the main C++ function of SWMM.
!
!history  S.E.BOURBAN (EDF), DYLAN, CELINE, OLIVIA (YUANSUAN)
!+        20/01/2024
!+        V8P5
!+   First version for testing calls to SWMM in a stand alone mode.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE INTERFACE_SWMM
      USE BIEF_DEF
      USE DECLARATIONS_SPECIAL
      USE OBS_SWMM
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(INOUT) :: NOBSCE
      TYPE(BIEF_FILE), INTENT(IN) :: FILSWI,FILSWO,FILSWR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, PARAMETER :: SIZELIGN = 30000
      CHARACTER(LEN=SIZELIGN) :: LIGNE
      INTEGER :: IDEB,IFIN,ILIN
!
!=======================================================================
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     GET THE NUMBER OF SWMM NODES
!
!     __________________________________________________________________
!     READ THE FILE ONE TIME IN FULL TO SIZE UP ITS CONTENT
!     ( TODO: REPLACE GOTO STATEMENTS BY WHILE STATEMENT )
      REWIND(FILSWI%LU)
      IDEB = 0
!     __________________________________________________________________
!     SKIP USELESS INFORMATION
!
 101  READ(FILSWI%LU,FMT='(A)',ERR=103,END=104) LIGNE
      IDEB = IDEB + 1
      GOTO 102
!
 103  CONTINUE
      WRITE(LU,*) 'ERROR WHILE READING THE SWMM INPUT FILE'
      WRITE(LU,*) 'PROBABLY A PROBLEM OF FORMAT'
      WRITE(LU,*) 'ANY WINDOWS CARRIAGE RETURNS ON UNIX OR LINUX'
      WRITE(LU,*) 'GUILTY LINE:'
      WRITE(LU,*) LIGNE
      CALL PLANTE(1)
      STOP
!
 104  CONTINUE
      WRITE(LU,*) 'ERROR WHILE READING THE SWMM INPUT FILE'
      WRITE(LU,*) 'END OF FILE REACHED BEFORE FINDING [COORDINATES]'
      CALL PLANTE(1)
      STOP
!
 102  CONTINUE
      IF( LIGNE(1:13).NE.'[COORDINATES]' ) GOTO 101
!     __________________________________________________________________
!     SKIP HEQDER LIGNES
!
 111  READ(FILSWI%LU,FMT='(A)',ERR=103) LIGNE
      IDEB = IDEB + 1
      IF( LIGNE(1:2).EQ.';;' ) GOTO 111
!     __________________________________________________________________
!     COUNT NUMBER OF POINTS
!
      N_CTRLJCTS = -1
      IDEB = IDEB - 1
      IFIN = IDEB
 121  READ(FILSWI%LU,FMT='(A)',ERR=103) LIGNE
      IFIN = IFIN + 1
      IF( LIGNE(1:1).NE.' ' ) GOTO 121    ! /!\ ASSU:PTION
      N_CTRLJCTS = IFIN - IDEB
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     ALLOCATE MEMORY FOR TELEMAC
!
      ALLOCATE(OBS_SWM(N_CTRLJCTS))
      WRITE(*,*) "NUMBER OF JUNCTIONS FOUND: ",N_CTRLJCTS
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     PARSE THE FILE ANOTHER TIME TO STORE ITS COORDIATES
!     /!\ SHALL BE REPLACED BY A FUNCTION
!
!     __________________________________________________________________
!     SKIP HEADER FILE
!
      REWIND(FILSWI%LU)
      DO ILIN = 1,IDEB
        READ(FILSWI%LU,*)
      ENDDO
!     __________________________________________________________________
!     PARSE RELEVANT LIGNES
!
      DO ILIN = 1,N_CTRLJCTS
        READ(FILSWI%LU,FMT='(A)') LIGNE
!     __________________________________________________________________
!     FOR ONE ENTRY: PARSE NAME AND ASSOCIATED COORDINATES
!
        IFIN = 1
        IDEB = IFIN
!
!       IDENTIFY FIRST CHARACTER OF NAME
 202    IF((LIGNE(IDEB:IDEB).EQ.' '.OR.LIGNE(IDEB:IDEB).EQ.CHAR(9))
     &     .AND.IDEB.LT.SIZELIGN) THEN
          IDEB = IDEB + 1
          GOTO 202
        ENDIF
!       IDENTIFY LAST CHARACTER OF NAME ( TODO: USE A WHILE STATEMENT )
        IFIN = IDEB
 203    IF( LIGNE(IFIN:IFIN).NE.' '.AND.LIGNE(IFIN:IFIN).NE.CHAR(9)
     &     .AND.IFIN.LT.SIZELIGN) THEN
          IFIN = IFIN + 1
          GOTO 203
        ENDIF
!
        IF( IDEB.EQ.IFIN ) GOTO 240  ! IDEB .EQ. IFIN .EQ. SIZELIGN
!
        OBS_SWM(ILIN)%GEO%NAME = '                '
        OBS_SWM(ILIN)%GEO%NAME(1:IFIN-IDEB+1) = LIGNE(IDEB:IFIN-1)
        READ(LIGNE(IFIN:SIZELIGN),*,ERR=154)
     &    OBS_SWM(ILIN)%GEO%CTRLS%CTRLX,OBS_SWM(ILIN)%GEO%CTRLS%CTRLY
        WRITE(*,*) "  > ",OBS_SWM(ILIN)%GEO%NAME(1:IFIN-IDEB+1),
     &    OBS_SWM(ILIN)%GEO%CTRLS%CTRLX,OBS_SWM(ILIN)%GEO%CTRLS%CTRLY
!
      ENDDO
!
 154  CONTINUE    ! /!\ MANAGE ERROR OF FORMAT
!
 240  CONTINUE
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     INITIATE SWMM STARTING WITH ALL 3 FILES
!
!     > LETTING SWMM OPEN THESE FILES, SO FIRST CLOSE THEM
      CLOSE(FILSWI%LU)
      CLOSE(FILSWO%LU)
      CLOSE(FILSWR%LU)
!     > OPEN FILES AND READ INPUT DATA
!      CALL SWMM_OPEN( FILSWI%NAME,FILSWO%NAME,FILSWR%NAME )
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     FINISH SETTING DEFAULTS FOR ALL JUNCTIONS
!
!     > WHAT SHOULD OTHERWISE BE DONE BY READ_FIC_OBS_SETTINGS
      DO ILIN = 1,N_CTRLJCTS
        OBS_SWM(ILIN)%GEO%OID = ILIN
        OBS_SWM(ILIN)%GEO%OBJ = ILIN
        OBS_SWM(ILIN)%GEO%NLAX = 4
        OBS_SWM(ILIN)%GEO%ALAX = 0.95D0
        OBS_SWM(ILIN)%GEO%ISPOND = .FALSE.
      ENDDO
!
!
!=======================================================================
!
      RETURN
      END
