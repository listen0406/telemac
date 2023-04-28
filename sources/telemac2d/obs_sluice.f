!                         *****************
                          MODULE OBS_SLUICE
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
      TYPE OBJ_SLUICE
!
        INTEGER OLAW,NOBS
        DOUBLE PRECISION A1SLUICE, A0SLUICE, CWSLUICE
        DOUBLE PRECISION ALPHAEBB, ALPHAFLOOD
!
        INTEGER :: NWORD = 11
        CHARACTER(LEN=32) :: KWORD(11) = (/
     &    'TYPE OF IMPLEMENTATION          ' ,    !  1: GEO%OMSK
     &    'TYPE OF HYDRAULIC LAW           ' ,    !  2: OLAW
     &    'NUMBER OF SLUICES WITHIN        ' ,    !  3: NOBS
     &    'SLUICE THROAT AREA              ' ,    !  4: A1SLUICE
     &    'SLUICE EXIT AREA                ' ,    !  5: A0SLUICE
     &    'WIDTH OF CAISSON                ' ,    !  6: CWSLUICE
     &    'DISCHARGE COEFFICIENT ON EBB    ' ,    !  7: ALPHAEBB
     &    'DISCHARGE COEFFICIENT ON FLOOD  ' ,    !  8: ALPHAFLOOD
     &    'TIME RELAXATION FACTOR          ' ,    !  9: GEO%ALAX
     &    'NUMBER OF RELAXATION STEPS      ' ,    ! 10: GEO%NLAX
     &    'DISTANCE OF INFLUENCE           ' /)   ! 11: GEO%EINF
!
        TYPE(OBJ_OBSTACLE) :: GEO
        TYPE(OBJ_VARIABLE) :: VAR
!
      END TYPE OBJ_SLUICE
!
!======================================================================
!
!       2) COMMON VARIABLES
!
!     NOTE:
!
!----------------------------------------------------------------------
!
      INTEGER N_SLUICES
      TYPE(OBJ_SLUICE), ALLOCATABLE, DIMENSION(:) :: OBS_SLU
!
!======================================================================
!
      CONTAINS
!
!======================================================================
!
!                    ********************************
                     SUBROUTINE READ_FIC_SLU_SETTINGS
!                    ********************************
!
     &( IFIC,I_SLU,IERR )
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
      INTEGER, INTENT(IN) ::  IFIC, I_SLU
      INTEGER, INTENT(INOUT) :: IERR
      INTEGER I, J, K0, K1, K2, K3, K4, K5
!
      CHARACTER*2500 STRING
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!     _________________________________________________________________
!     SET DEFAULT VALUES
!
      OBS_SLU(I_SLU)%GEO%OMSK = 1
      OBS_SLU(I_SLU)%OLAW = 1
      OBS_SLU(I_SLU)%NOBS = 1
      OBS_SLU(I_SLU)%A1SLUICE = 0.D0
      OBS_SLU(I_SLU)%A0SLUICE = 0.D0
      OBS_SLU(I_SLU)%CWSLUICE = 0.D0
      OBS_SLU(I_SLU)%ALPHAEBB = 0.D0
      OBS_SLU(I_SLU)%ALPHAFLOOD = 0.D0
      OBS_SLU(I_SLU)%GEO%ALAX = 0.95D0
      OBS_SLU(I_SLU)%GEO%NLAX = 4
      OBS_SLU(I_SLU)%GEO%EINF =  2.D0*OBS_SLU(I_SLU)%GEO%EPAI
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
      DO I = 1,OBS_SLU(I_SLU)%NWORD
        K5 = VERIFY(OBS_SLU(I_SLU)%KWORD(I), ' ', BACK=.TRUE.)
        IF (OBS_SLU(I_SLU)%KWORD(I)(1:K5).EQ.STRING(K1:K2) ) THEN
          J = I
        ENDIF
      END DO
!     _________________________________________________________________
!     SET THE VALUE OF THAT KEYWORD
!
      IF( J.EQ.1 ) THEN
        READ(STRING(K3:K4),*) OBS_SLU(I_SLU)%GEO%OMSK
      ELSEIF( J.EQ.2 ) THEN
        READ(STRING(K3:K4),*) OBS_SLU(I_SLU)%OLAW
      ELSEIF( J.EQ.3 ) THEN
        READ(STRING(K3:K4),*) OBS_SLU(I_SLU)%NOBS
      ELSEIF( J.EQ.4 ) THEN
        READ(STRING(K3:K4),*) OBS_SLU(I_SLU)%A1SLUICE
      ELSEIF( J.EQ.5 ) THEN
        READ(STRING(K3:K4),*) OBS_SLU(I_SLU)%A0SLUICE
      ELSEIF( J.EQ.6 ) THEN
        READ(STRING(K3:K4),*) OBS_SLU(I_SLU)%CWSLUICE
      ELSEIF( J.EQ.7 ) THEN
        READ(STRING(K3:K4),*) OBS_SLU(I_SLU)%ALPHAEBB
      ELSEIF( J.EQ.8 ) THEN
        READ(STRING(K3:K4),*) OBS_SLU(I_SLU)%ALPHAFLOOD
      ELSEIF( J.EQ.9 ) THEN
        READ(STRING(K3:K4),*) OBS_SLU(I_SLU)%GEO%ALAX
      ELSEIF( J.EQ.10 ) THEN
        READ(STRING(K3:K4),*) OBS_SLU(I_SLU)%GEO%NLAX
      ELSEIF( J.EQ.11 ) THEN
        READ(STRING(K3:K4),*) OBS_SLU(I_SLU)%GEO%EINF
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
                        SUBROUTINE GET_SLU_BLOCKAGE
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
!     OBS_SLU(J)%GEO%OMSK:
!     1: MASKEL IS MODIFIED ONLY WHERE THE OBSTACLE CROSSES THE MESM
!     2: POROS IS MODIFIED ONLY WHERE THE OBSTACLE CROSSES THE MESM
!     3: MASKEL IS MODIFIED WITHIN THE EPAI-ZONE OF THE OBSTACLE
!     4: POROS IS MODIFIED WITHIN THE EPAI-ZONE OF THE OBSTACLE
!
!     _________________________________________________________________
!     SIMPLEST MASKING / POROSITY
!
!     USE OF MASKOB
      IF( OBS_SLU(J)%GEO%OMSK.EQ.1 .OR.
     &    OBS_SLU(J)%GEO%OMSK.EQ.3 ) THEN
        DO I = 1,OBS_SLU(J)%GEO%NELMSK
          OBS_SLU(J)%GEO%BLOCKAL(I) = 0.D0
        ENDDO
!     USE OF POROS
      ELSEIF( OBS_SLU(J)%GEO%OMSK.EQ.2 .OR.
     &        OBS_SLU(J)%GEO%OMSK.EQ.4 ) THEN
        DO I = 1,OBS_SLU(J)%GEO%NELMSK
          OBS_SLU(J)%GEO%BLOCKAL(I) = 1.D0
        ENDDO
      ENDIF
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_SLU_BLOCKAGE
!
!======================================================================
!
!                       **************************
                        SUBROUTINE GET_SLU_SOURCES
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
      END SUBROUTINE GET_SLU_SOURCES
!
!======================================================================
!
      END MODULE OBS_SLUICE
