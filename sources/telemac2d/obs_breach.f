!                         *****************
                          MODULE OBS_BREACH
!                         *****************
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
      USE BIEF, ONLY : IPID
      USE OBS_GEOMETRY, ONLY : OBS_GEO, OBJ_OBSTACLE, OBJ_VARIABLE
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
      TYPE OBJ_BREACH
!
!       "Number of breaches":
!         AUTOMATICALLY COMPUTED GIVEN A NUMBER OF POLYGONS
!       "Width of the polygon defining the breaches (in m)":
!         THIS COULD EITHER BE DEFINED BY EPAI ON THE POLYGON
!         OR BY THE DEPTH AT WHICH THE BREACH IS WITHIN THE DYKE
!         IN COMBINATION WITH THE LATERAL EXPANSION OF THE BREACH
!       "Option for the breaching initiation (from 1 to 3)":
!         OINI = TO BE ASSOCIATED WITH THE APPROPRIATE CODE
!       If the option of breaching initiation is at a given time
!       (option 1): "breach opening moment (in seconds)":
!         ATINI = TO BE ASSOCIATED WITH THE APPROPRIATE CODE
!       If option of breaching initiation corresponds to controlling
!       water level of breach with global node (option 3):
!       "number of global node controlling the breach":
!         AUTOMATICALLY COMPUTED UPSTREAM OF THE POLYGON
!       "control level of the breach (in m)":
!         SLINI = TO BE ASSOCIATED WITH THE APPROPRIATE CODE
!       "Duration of the breaching process (in s)":
!         DURATION = TO BE ASSOCIATED WITH THE APPROPRIATE CODE
!       "Option for lateral growth (from 1 to 10)":
!         OLAT = TO BE ASSOCIATED WITH THE APPROPRIATE CODE
!       "Final bottom altitude of the breach (in m)":
!         ZFEND = TO BE ASSOCIATED WITH THE APPROPRIATE CODE
!       "Number of points of the polyline defining the breach" and
!       "Description of the polyline (points with x and y coordinates)"
!         PROVIDED THROUGH THE SHAPE FILE
!
        INTEGER OLAW,OINI,OLAT
        DOUBLE PRECISION ATINI,SLINI,POSITION,DURATION,ZFEND
!
        INTEGER :: NWORD = 12
        CHARACTER(LEN=32) :: KWORD(12) = (/
     &    'TYPE OF IMPLEMENTATION          ' ,    !  1: GEO%OMSK
     &    'TYPE OF HYDRAULIC LAW           ' ,    !  2: OLAW
     &    'OPTION FOR BREACH INITIATION    ' ,    !  3: OINI
     &    'TRIGGER TIME FOR BREACH         ' ,    !  4: ATINI
     &    'TRIGGER WATER LEVEL FOR BREACH  ' ,    !  5: SLINI
     &    'POSITION OF BREACH INITIATION   ' ,    !  6: POSITION
     &    'DURATION OF BREACH PROCESS      ' ,    !  7: DURATION
     &    'OPTION FOR LATERAL GROWTH       ' ,    !  8: OLAT
     &    'TARGET DEPTH FOR BREACH         ' ,    !  9: ZFEND
     &    'TIME RELAXATION FACTOR          ' ,    ! 10: GEO%ALAX
     &    'NUMBER OF RELAXATION STEPS      ' ,    ! 11: GEO%NLAX
     &    'DISTANCE OF INFLUENCE           ' /)   ! 12: GEO%EINF
!
        TYPE(OBJ_OBSTACLE) :: GEO
        TYPE(OBJ_VARIABLE) :: VAR
!
      END TYPE OBJ_BREACH
!
!======================================================================
!
!       2) COMMON VARIABLES
!
!     NOTE:
!
!----------------------------------------------------------------------
!
      INTEGER N_BREACHES
      TYPE(OBJ_BREACH), ALLOCATABLE, DIMENSION(:) :: OBS_BRC
!
!======================================================================
!
      CONTAINS
!
!======================================================================
!
!                    ********************************
                     SUBROUTINE READ_FIC_BRC_SETTINGS
!                    ********************************
!
     &( IFIC,I_BRC,IERR )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER, INTENT(IN) ::  IFIC, I_BRC
      INTEGER, INTENT(INOUT) :: IERR
      INTEGER I, J, K0, K1, K2, K3, K4, K5
!
      CHARACTER*2500 STRING
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!     _________________________________________________________________
!     SET DEFAULT VALUES
!
      OBS_BRC(I_BRC)%GEO%OMSK = 1
      OBS_BRC(I_BRC)%OLAW = 1
      OBS_BRC(I_BRC)%OINI = 1
      OBS_BRC(I_BRC)%ATINI = 0.D0
      OBS_BRC(I_BRC)%SLINI = 0.D0
      OBS_BRC(I_BRC)%POSITION = 0.5D0
      OBS_BRC(I_BRC)%DURATION = 86400.D0
      OBS_BRC(I_BRC)%OLAT = 1
      OBS_BRC(I_BRC)%ZFEND = 0.D0
      OBS_BRC(I_BRC)%GEO%ALAX = 0.95D0
      OBS_BRC(I_BRC)%GEO%NLAX = 4
      OBS_BRC(I_BRC)%GEO%EINF = 2.D0*OBS_BRC(I_BRC)%GEO%EPAI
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
      J = 0
      DO I = 1,OBS_BRC(I_BRC)%NWORD
        K5 = VERIFY(OBS_BRC(I_BRC)%KWORD(I), ' ', BACK=.TRUE.)
        IF (OBS_BRC(I_BRC)%KWORD(I)(1:K5).EQ.STRING(K1:K2) ) THEN
          J = I
        ENDIF
      END DO
!     _________________________________________________________________
!     SET THE VALUE OF THAT KEYWORD
!
      IF( J.EQ.1 ) THEN
        READ(STRING(K3:K4),*) OBS_BRC(I_BRC)%GEO%OMSK
      ELSEIF( J.EQ.2 ) THEN
        READ(STRING(K3:K4),*) OBS_BRC(I_BRC)%OLAW
      ELSEIF( J.EQ.3 ) THEN
        READ(STRING(K3:K4),*) OBS_BRC(I_BRC)%OINI
      ELSEIF( J.EQ.4 ) THEN
        READ(STRING(K3:K4),*) OBS_BRC(I_BRC)%ATINI
      ELSEIF( J.EQ.5 ) THEN
        READ(STRING(K3:K4),*) OBS_BRC(I_BRC)%SLINI
      ELSEIF( J.EQ.6 ) THEN
        READ(STRING(K3:K4),*) OBS_BRC(I_BRC)%POSITION
      ELSEIF( J.EQ.7 ) THEN
        READ(STRING(K3:K4),*) OBS_BRC(I_BRC)%DURATION
      ELSEIF( J.EQ.8 ) THEN
        READ(STRING(K3:K4),*) OBS_BRC(I_BRC)%OLAT
      ELSEIF( J.EQ.9 ) THEN
        READ(STRING(K3:K4),*) OBS_BRC(I_BRC)%ZFEND
      ELSEIF( J.EQ.10 ) THEN
        READ(STRING(K3:K4),*) OBS_BRC(I_BRC)%GEO%ALAX
      ELSEIF( J.EQ.11 ) THEN
        READ(STRING(K3:K4),*) OBS_BRC(I_BRC)%GEO%NLAX
      ELSEIF( J.EQ.12 ) THEN
        READ(STRING(K3:K4),*) OBS_BRC(I_BRC)%GEO%EINF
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
!                       ***************************
                        SUBROUTINE GET_BRC_BLOCKAGE
!                       ***************************
!
     &( J,AT,LT )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V8P3
!+        FIRST IMPLEMENTATION
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| O             |<->| AN OBSTACLE' GEOMETRY, FOR ANY OBSTACLE
!| LT            |-->| CURRENT TIME ITERATION (FROM 0 AT THE START)
!| AT            |-->| CURRENT TIME IN SECOND
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
      INTEGER, INTENT(IN) :: J,LT
      DOUBLE PRECISION, INTENT(IN) :: AT
!
      INTEGER I, N1,N2, NE, IP
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     OBS_BRC(J)%GEO%OMSK:
!     1: MASKEL IS MODIFIED ONLY WHERE THE OBSTACLE CROSSES THE MESM
!     2: POROS IS MODIFIED ONLY WHERE THE OBSTACLE CROSSES THE MESM
!     3: MASKEL IS MODIFIED WITHIN THE EPAI-ZONE OF THE OBSTACLE
!     4: POROS IS MODIFIED WITHIN THE EPAI-ZONE OF THE OBSTACLE
!
!     _________________________________________________________________
!     SIMPLEST MASKING / POROSITY
!
!     USE OF MASKOB
      IF( OBS_BRC(J)%GEO%OMSK.EQ.1 .OR.
     &    OBS_BRC(J)%GEO%OMSK.EQ.3 ) THEN
        DO I = 1,OBS_BRC(J)%GEO%NELMSK
          OBS_BRC(J)%GEO%BLOCKAL(I) = 0.D0
        ENDDO
!     USE OF POROS
      ELSEIF( OBS_BRC(J)%GEO%OMSK.EQ.2 .OR.
     &        OBS_BRC(J)%GEO%OMSK.EQ.4 ) THEN
        DO I = 1,OBS_BRC(J)%GEO%NELMSK
          OBS_BRC(J)%GEO%BLOCKAL(I) = 1.D0
        ENDDO
      ENDIF
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_BRC_BLOCKAGE
!
!======================================================================
!
!                       **************************
                        SUBROUTINE GET_BRC_SOURCES
!                       **************************
!
     &( J,AT,LT )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V8P3
!+        FIRST IMPLEMENTATION
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| O             |<->| AN OBSTACLE' GEOMETRY, FOR ANY OBSTACLE
!| LT            |-->| CURRENT TIME ITERATION (FROM 0 AT THE START)
!| AT            |-->| CURRENT TIME IN SECOND
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
      INTEGER, INTENT(IN) :: J,LT
      DOUBLE PRECISION, INTENT(IN) :: AT
!
      INTEGER I, N1,N2, NE, IP
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     _________________________________________________________________
!
!
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_BRC_SOURCES
!
!======================================================================
!
      END MODULE OBS_BREACH
