!                         ******************
                          MODULE OBS_CLOSURE
!                         ******************
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief    Module containing all subroutines to deal with obstacles
!+        defined as masked or porous areas through which fluxes
!+        are computed or controlled.
!
!history  S.E. BOURBAN (EDF R&D)
!+        01/02/2021
!+        V8P3
!+        Initial implementation.
!+        This work is inspired from work done at HRW by M.S. TURNBULL
!+        together with S.E. BOURBAN
!
!details
!+       One polyline can be used by multiple obstacle definitions
!+         for instance if weirs of different crests are placed
!+         within the same barrier.
!+       Only one polyline can be used to mask an aera.
!+       The upstream and downstream sides of a polyline depends on
!+         the orientation of the polyline - upstream is on the right
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF_DEF, ONLY : IPID
      USE OBS_GEOMETRY, ONLY : OBJ_OBSTACLE
!
      IMPLICIT NONE
!
!======================================================================
!
!       1) TYPES OF STRUCTURES
!
!     NOTE:
!
!----------------------------------------------------------------------
!
      TYPE OBJ_CLOSURE
!
        DOUBLE PRECISION POBS
!
        INTEGER :: NWORD = 5
        CHARACTER(LEN=32) :: KWORD(5) = (/
     &    'TYPE OF IMPLEMENTATION          ' ,    !  1: GEO%OMSK
     &    'POROSITY OF THE OBSTACLE        ' ,    !  2: POBS
     &    'TIME RELAXATION FACTOR          ' ,    !  3: GEO%ALAX
     &    'NUMBER OF RELAXATION STEPS      ' ,    !  4: GEO%NLAX
     &    'DISTANCE OF INFLUENCE           ' /)   !  5: GEO%EINF
!
        TYPE(OBJ_OBSTACLE) :: GEO
!
      END TYPE OBJ_CLOSURE
!
!======================================================================
!
!       2) COMMON VARIABLES
!
!     NOTE:
!
!----------------------------------------------------------------------
!
      INTEGER N_CLOSURES
      TYPE(OBJ_CLOSURE), ALLOCATABLE, DIMENSION(:) :: OBS_CLS
!
!======================================================================
!
      CONTAINS
!
!======================================================================
!
!                     ********************************
                      SUBROUTINE READ_FIC_CLS_SETTINGS
!                     ********************************
!
     &( IFIC,J,IERR )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief    Set a default value for all parameters defining the obstacle
!+        (see DICO in the module declaration above).
!+        Then reads and set these with the values read from the user
!+        file : FILE OF SETTINGS FOR THE OBSTACLES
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
      CHARACTER(LEN=2500) :: STRING
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!     _________________________________________________________________
!     SET DEFAULT VALUES
!
      OBS_CLS(J)%GEO%OMSK = 1
      OBS_CLS(J)%POBS = 0.D0
      OBS_CLS(J)%GEO%ALAX = 0.95D0
      OBS_CLS(J)%GEO%NLAX = 4
      OBS_CLS(J)%GEO%EINF = OBS_CLS(J)%GEO%EPAI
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
      DO I = 1,OBS_CLS(J)%NWORD
        K5 = VERIFY(OBS_CLS(J)%KWORD(I), ' ', BACK=.TRUE.)
        IF (OBS_CLS(J)%KWORD(I)(1:K5).EQ.STRING(K1:K2) ) THEN
          K = I
        ENDIF
      END DO
!     _________________________________________________________________
!     SET THE VALUE OF THAT KEYWORD
!
      IF( K.EQ.1 ) THEN
        READ(STRING(K3:K4),*) OBS_CLS(J)%GEO%OMSK
      ELSEIF( K.EQ.2 ) THEN
        READ(STRING(K3:K4),*) OBS_CLS(J)%POBS
      ELSEIF( K.EQ.3 ) THEN
        READ(STRING(K3:K4),*) OBS_CLS(J)%GEO%ALAX
      ELSEIF( K.EQ.4 ) THEN
        READ(STRING(K3:K4),*) OBS_CLS(J)%GEO%NLAX
      ELSEIF( K.EQ.5 ) THEN
        READ(STRING(K3:K4),*) OBS_CLS(J)%GEO%EINF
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
      END MODULE OBS_CLOSURE
