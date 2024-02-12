!                          ***************
                           MODULE OBS_SWMM
!                          ***************
!
!**********************************************************************
! BIEF   V8P5
!**********************************************************************
!
!brief
!+      Principal module to interface with SWMM from the US-EPA.
!
!history  S.E.BOURBAN (EDF), DYLAN, CELINE, OLIVIA (YUANSUAN)
!+        20/01/2024
!+        V8P5
!+    First implementation within the obstacle structure.
!
!details
!+      Principal module to interface with the open source software
!+        SWMM from the US-EPA (Storm Water Management Model), which
!+        predicts runoff quantity and quality from drainage systems
!+      SWMM is written in C/C++. The TELEMAC module SWMM provides
!+        Fortran interfaces to the main C/C++ function of SWMM.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF, ONLY : IPID
      USE OBS_GEOMETRY, ONLY :
     &  OBJ_OBSTACLE, OBJ_JUNCTION, OBJ_VARIABLES, S_SMOOTH, T_SMOOTH
!
      IMPLICIT NONE
!
!======================================================================
!
!     STRUCTURE OBJ_SWMM
!      > KWORD and parameters, GEO, VAR and JCT
!
!----------------------------------------------------------------------
!
      TYPE OBJ_SWMM
!
        INTEGER :: OLAW = 1
        DOUBLE PRECISION :: ALPHA = 0.4D0
        CHARACTER(LEN=32) :: NPOND = '                                '
!
        INTEGER :: NWORD = 6
        CHARACTER(LEN=32) :: KWORD(6) = (/
     &    'TYPE OF HYDRAULIC LAW           ' ,    !  1: OLAW
     &    'DISCHARGE COEFFICIENT           ' ,    !  2: ALPHA
     &    'TIME RELAXATION FACTOR          ' ,    !  3: GEO%ALAX
     &    'NUMBER OF RELAXATION STEPS      ' ,    !  4: GEO%NLAX
     &    'DISTANCE OF INFLUENCE           ' ,    !  5: GEO%EINF
     &    'NAME OF THE PAIRED STORAGE POND ' /)   !  6: NPOND
!
        TYPE(OBJ_OBSTACLE) :: GEO
        TYPE(OBJ_VARIABLES) :: VAR
!
      END TYPE OBJ_SWMM
!
!======================================================================
!
!     SAVED ARRAY OF JUNCTIONS (SIMILAR TO OBJ_CTRL)
!
      INTEGER N_CTRLJCTS
      TYPE(OBJ_SWMM), ALLOCATABLE, DIMENSION(:) :: OBS_SWM
!
!======================================================================
!
      CONTAINS
!
!======================================================================
!
!                    ********************************
                     SUBROUTINE READ_FIC_SWM_SETTINGS
!                    ********************************
!
     &( IFIC,J,IERR )
!
!**********************************************************************
! BIEF   V8P5
!**********************************************************************
!
!brief    Set a default value for all parameters defining junctions
!+        (see DICO in the module declaration above).
!+        Then reads and set these with the values read from the user
!+        file : FILE OF SETTINGS FOR THE CONTROL LOCATION to
!
!history  S.E. BOURBAN (EDF R&D)
!+        01/02/2021
!+        V8P3
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| IFIC    |-->| UNIT DEFINING FILE OF SETTINGS FOR THE OBSTACLES
!| J       |-->| ID NUMBER OF THE OBSTACLE
!| IERR    |<--| ERROR CODE IN CASE OF TROUBLES
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER, INTENT(IN) ::  IFIC, J
      INTEGER, INTENT(INOUT) :: IERR
      INTEGER I, K, K0, K1, K2, K3, K4, K5
!
      CHARACTER*2500 STRING
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!     _________________________________________________________________
!     DEFAULT VALUES ARE SET
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!     _________________________________________________________________
!     READ NUMBER OF OBSTACLES FOR MEMORY ALLOCATION
!
 100  CONTINUE
!
      READ(IFIC,'(A)',END=201) STRING
      CALL MAJUS(STRING)
!
      K1 = VERIFY(STRING, ' ')
      IF( K1.EQ.0 ) THEN
        GO TO 100
      ELSEIF( STRING(K1:K1).EQ.'#' ) THEN
        GO TO 100
      ENDIF
!     _________________________________________________________________
!     PARSE SIZES OF ( KEYWORD : VALUE )
!
!     STRIP SPACES
      K4 = VERIFY(STRING, ' ', BACK=.TRUE.)
!     MOVE TO THE COLUMN SYMBOL
      K0 =  MAX( INDEX(STRING(K1:K4), ':'),
     &           INDEX(STRING(K1:K4), '=') ) + K1-1
!     STRIP TO THE END OF THE FIRST KEYWORD
      K2 = VERIFY(STRING(K1:K0-1), ' ',BACK=.TRUE.) + K1-1
!     MOVE AFTER THE COLUMN SYMBOL
      K3 = VERIFY(STRING(K0+1:K4), ' ') + K0
!     _________________________________________________________________
!     FIND THE ASSOCIATED KEYWORD
!
      K = 0
      DO I = 1,OBS_SWM(J)%NWORD
        K5 = VERIFY(OBS_SWM(J)%KWORD(I), ' ', BACK=.TRUE.)
        IF (OBS_SWM(J)%KWORD(I)(1:K5).EQ.STRING(K1:K2) ) THEN
          K = I
        ENDIF
      END DO
!     _________________________________________________________________
!     SET THE VALUE OF THAT KEYWORD
!
      IF( K.EQ.1 ) THEN
        READ(STRING(K3:K4),*) OBS_SWM(J)%OLAW
      ELSEIF( K.EQ.2 ) THEN
        READ(STRING(K3:K4),*) OBS_SWM(J)%ALPHA
      ELSEIF( K.EQ.3 ) THEN
        READ(STRING(K3:K4),*) OBS_SWM(J)%GEO%ALAX
      ELSEIF( K.EQ.4 ) THEN
        READ(STRING(K3:K4),*) OBS_SWM(J)%GEO%NLAX
      ELSEIF( K.EQ.5 ) THEN
        READ(STRING(K3:K4),*) OBS_SWM(J)%GEO%EINF
      ELSEIF( K.EQ.6 ) THEN
        READ(STRING(K3:K4),*) OBS_SWM(J)%NPOND
      ELSE
        BACKSPACE(IFIC)
        RETURN
      ENDIF
!
      GOTO 100
!
 201  CONTINUE
      IERR = -1
!
!----------------------------------------------------------------------
!
      RETURN
      END
!
!======================================================================
!
!                      ***************************
               INTEGER FUNCTION FIND_IN_SWMM_NAMES
!                      ***************************
!
     &( NAME )
!
!**********************************************************************
! BIEF   V8P5
!**********************************************************************
!
!brief    Get the ID of a junction in SWMM knowing its NAME, and given
!           the oredered list of NAMES found in the INP file.
!         Return the index in the list if found.
!         Fail and STOP if NAME is not found.
!
!history  S.E.BOURBAN (EDF), DYLAN, CELINE, OLIVIA (YUANSUAN)
!+        20/01/2024
!+        V8P5
!+   First version for testing calls to SWMM in a stand alone mode.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| NAME    |-->| NAME OF THE JUNCTION AS DEFINED IN THE SWMM MODEL
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!!
      CHARACTER(LEN=32) :: NAME
!
      INTEGER I_SWM,J
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!     _________________________________________________________________
!     LOOP OVER ALL GEO % NAMES IN THE SAME ORDER AS READ FROM INP FILE
!
      I_SWM = 0
      J = 0
      DO WHILE ( I_SWM.EQ.0 .AND. J.LE.N_CTRLJCTS )
        J = J + 1
        IF( NAME(1:32).EQ.OBS_SWM(J)%GEO%NAME(1:32) ) I_SWM = J
      ENDDO
!
      IF( I_SWM.EQ.0 ) THEN
        WRITE(LU,*) '/!\ FUNCTION FIND_IN_SWMM_NAMES'
        WRITE(LU,*) '    I COULD NOT FIND THE FOLLOWING NAME IN THE'
        WRITE(LU,*) '    LIST PROVIDED BY SWMM : ',NAME
        CALL PLANTE(1)
        STOP
      ENDIF
!
      FIND_IN_SWMM_NAMES = I_SWM
!
!----------------------------------------------------------------------
!
      RETURN
      END
!
!======================================================================
!
      END MODULE OBS_SWMM
