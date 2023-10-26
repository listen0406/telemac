!                        ******************
                         MODULE OBS_CTRLLOC
!                        ******************
!
!**********************************************************************
! BIEF   V8P5
!**********************************************************************
!
!brief    Module containing all subroutines to deal with
!+        the specifics of a control location, defined as an area
!+        within which variables are computed and smoothed.
!
!history  S.E. BOURBAN (EDF R&D)
!+        20/06/2023
!+        V8P5
!+        Initial implementation.
!
!details
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF, ONLY : IPID
      USE OBS_GEOMETRY, ONLY :
     &  OBJ_OBSTACLE, OBJ_VARIABLES, S_SMOOTH, T_SMOOTH
!
      IMPLICIT NONE
!
!======================================================================
!
!     STRUCTURE OBJ_CTRL
!      > KWORD and parameters, GEO and VAR
!
      TYPE OBJ_CTRL
!
        INTEGER :: NWORD = 5
        CHARACTER(LEN=32) :: KWORD(5) = (/
     &    'TIME RELAXATION FACTOR          ' ,    !  1: LOC%ALAX
     &    'NUMBER OF RELAXATION STEPS      ' ,    !  2: LOC%NLAX
     &    'ABSCISSAE OF CONTROL LOCATION   ' ,    !  3: LOC%CTRLX
     &    'ORDINATE OF CONTROL LOCATION    ' ,    !  4: LOC%CTRLY
     &    'DISTANCE OF INFLUENCE           ' /)   !  5: LOC%CTRLR
!
        TYPE(OBJ_OBSTACLE) :: GEO
        TYPE(OBJ_VARIABLES) :: VAR
!
      END TYPE OBJ_CTRL
!
!======================================================================
!
!     SAVED ARRAY OF CONTROL LOCATIONS (OBJ_CTRL)
!
      INTEGER N_CTRLLOCS
      TYPE(OBJ_CTRL), ALLOCATABLE, DIMENSION(:) :: OBS_CTR
!
!======================================================================
!
      CONTAINS
!
!======================================================================
!
!                    ********************************
                     SUBROUTINE READ_FIC_CTR_SETTINGS
!                    ********************************
!
     &( IFIC,J,IERR,NTRAC )
!
!**********************************************************************
! BIEF   V8P5
!**********************************************************************
!
!brief    Set a default value for all parameters defining the location
!+        (see DICO in the module declaration above).
!+        Then reads and set these with the values read from the user
!+        file : FILE OF SETTINGS FOR THE CONTROL LOCATION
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
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
      INTEGER, INTENT(IN) ::  IFIC, J, NTRAC
      INTEGER, INTENT(INOUT) :: IERR
      INTEGER I, K, K0, K1, K2, K3, K4, K5
!
      CHARACTER*2500 STRING
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!     _________________________________________________________________
!     SET DEFAULT VALUES
!
      OBS_CTR(J)%GEO%ALAX = 0.95D0
      OBS_CTR(J)%GEO%NLAX = 4
      OBS_CTR(J)%GEO%CTRLS%CTRLX = 0.D0
      OBS_CTR(J)%GEO%CTRLS%CTRLY = 0.D0
      OBS_CTR(J)%GEO%CTRLS%CTRLR = -1.D0  ! CTRL IGNORED IF (-)
      OBS_CTR(J)%VAR%DEJA = .FALSE.
      OBS_CTR(J)%VAR%NTRAC = MAX( 1,NTRAC )
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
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
      DO I = 1,OBS_CTR(J)%NWORD
        K5 = VERIFY(OBS_CTR(J)%KWORD(I), ' ', BACK=.TRUE.)
        IF (OBS_CTR(J)%KWORD(I)(1:K5).EQ.STRING(K1:K2) ) THEN
          K = I
        ENDIF
      END DO
!     _________________________________________________________________
!     SET THE VALUE OF THAT KEYWORD
!
      IF( K.EQ.1 ) THEN
        READ(STRING(K3:K4),*) OBS_CTR(J)%GEO%ALAX
      ELSEIF( K.EQ.2 ) THEN
        READ(STRING(K3:K4),*) OBS_CTR(J)%GEO%NLAX
      ELSEIF( K.EQ.3 ) THEN
        READ(STRING(K3:K4),*) OBS_CTR(J)%GEO%CTRLS%CTRLX
      ELSEIF( K.EQ.4 ) THEN
        READ(STRING(K3:K4),*) OBS_CTR(J)%GEO%CTRLS%CTRLY
      ELSEIF( K.EQ.5 ) THEN
        READ(STRING(K3:K4),*) OBS_CTR(J)%GEO%CTRLS%CTRLR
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
      END MODULE OBS_CTRLLOC
