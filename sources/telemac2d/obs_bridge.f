!                         *****************
                          MODULE OBS_BRIDGE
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
      USE OBS_GEOMETRY, ONLY : OBS_GEO, OBJ_OBSTACLE, GET_OBS_VAR
      USE OBS_HYDRAULICS, ONLY : GET_BDG_HYDRAULICS,SMOOTH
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
      TYPE OBJ_BRIDGE
!
        INTEGER OLAW
        DOUBLE PRECISION YS,YT,YD, ALPHA
!
        INTEGER :: NWORD = 10
        CHARACTER(LEN=32) :: KWORD(10) = (/
     &    'TYPE OF IMPLEMENTATION          ' ,    !  1: GEO%OMSK
     &    'TYPE OF HYDRAULIC LAW           ' ,    !  2: OLAW
     &    'OPEN WIDTH                      ' ,    !  3: GEO%WIDTH
     &    'CREST ELEVATION                 ' ,    !  4: YS
     &    'UNDER DECKING ELEVATION         ' ,    !  5: YD
     &    'ABOVE DECKING ELEVATION         ' ,    !  6: YT
     &    'DISCHARGE COEFFICIENT           ' ,    !  7: ALPHA
     &    'TIME RELAXATION FACTOR          ' ,    !  8: GEO%ALAX
     &    'NUMBER OF RELAXATION STEPS      ' ,    !  9: GEO%NLAX
     &    'DISTANCE OF INFLUENCE           ' /)   ! 10: GEO%EINF
!
        TYPE(OBJ_OBSTACLE) :: GEO
        TYPE(OBJ_VARIABLE) :: VAR
!
      END TYPE OBJ_BRIDGE
!
!======================================================================
!
!       2) COMMON VARIABLES
!
!     NOTE:
!
!----------------------------------------------------------------------
!
      INTEGER N_BRIDGES
      TYPE(OBJ_BRIDGE), ALLOCATABLE, DIMENSION(:) :: OBS_BDG
!
!======================================================================
!
      CONTAINS
!
!======================================================================
!
!                    ********************************
                     SUBROUTINE READ_FIC_BDG_SETTINGS
!                    ********************************
!
     &( IFIC,I_BDG,IERR )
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
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
      INTEGER, INTENT(IN) ::  IFIC, I_BDG
      INTEGER, INTENT(INOUT) :: IERR
      INTEGER I, J, K0, K1, K2, K3, K4, K5
!
      CHARACTER*2500 STRING
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!     _________________________________________________________________
!     SET DEFAULT VALUES
!
      OBS_BDG(I_BDG)%GEO%OMSK = 1
      OBS_BDG(I_BDG)%OLAW = 1
      OBS_BDG(I_BDG)%GEO%WIDTH = -1.D0  ! USE THE COMPUTED WIDTH IF < 0
      OBS_BDG(I_BDG)%YS = 0.D0
      OBS_BDG(I_BDG)%YD = HUGE(1.D0)
      OBS_BDG(I_BDG)%YT = 2.D0 * OBS_BDG(I_BDG)%YD
      OBS_BDG(I_BDG)%ALPHA = 0.4D0
      OBS_BDG(I_BDG)%GEO%ALAX = 0.95D0
      OBS_BDG(I_BDG)%GEO%NLAX = 4
      OBS_BDG(I_BDG)%GEO%EINF = 2.D0*OBS_BDG(I_BDG)%GEO%EPAI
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
      DO I = 1,OBS_BDG(I_BDG)%NWORD
        K5 = VERIFY(OBS_BDG(I_BDG)%KWORD(I), ' ', BACK=.TRUE.)
        IF (OBS_BDG(I_BDG)%KWORD(I)(1:K5).EQ.STRING(K1:K2) ) THEN
          J = I
        ENDIF
      END DO
!     _________________________________________________________________
!     SET THE VALUE OF THAT KEYWORD
!
      IF( J.EQ.1 ) THEN
        READ(STRING(K3:K4),*) OBS_BDG(I_BDG)%GEO%OMSK
      ELSEIF( J.EQ.2 ) THEN
        READ(STRING(K3:K4),*) OBS_BDG(I_BDG)%OLAW
      ELSEIF( J.EQ.3 ) THEN
        READ(STRING(K3:K4),*) OBS_BDG(I_BDG)%GEO%WIDTH
      ELSEIF( J.EQ.4 ) THEN
        READ(STRING(K3:K4),*) OBS_BDG(I_BDG)%YS
      ELSEIF( J.EQ.5 ) THEN
        READ(STRING(K3:K4),*) OBS_BDG(I_BDG)%YD
      ELSEIF( J.EQ.6 ) THEN
        READ(STRING(K3:K4),*) OBS_BDG(I_BDG)%YT
      ELSEIF( J.EQ.7 ) THEN
        READ(STRING(K3:K4),*) OBS_BDG(I_BDG)%ALPHA
      ELSEIF( J.EQ.8 ) THEN
        READ(STRING(K3:K4),*) OBS_BDG(I_BDG)%GEO%ALAX
      ELSEIF( J.EQ.9 ) THEN
        READ(STRING(K3:K4),*) OBS_BDG(I_BDG)%GEO%NLAX
      ELSEIF( J.EQ.10 ) THEN
        READ(STRING(K3:K4),*) OBS_BDG(I_BDG)%GEO%EINF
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
                        SUBROUTINE GET_BDG_BLOCKAGE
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
!     OBS_BDG(J)%GEO%OMSK:
!     1: MASKEL IS MODIFIED ONLY WHERE THE OBSTACLE CROSSES THE MESM
!     3: MASKEL IS MODIFIED WITHIN THE EPAI-ZONE OF THE OBSTACLE
!
!     _________________________________________________________________
!     SIMPLEST MASKING / POROSITY
!
!     USE OF MASKOB
      IF( OBS_BDG(J)%GEO%OMSK.EQ.1 .OR.
     &    OBS_BDG(J)%GEO%OMSK.EQ.3 ) THEN
        DO I = 1,OBS_BDG(J)%GEO%NELMSK
          OBS_BDG(J)%GEO%BLOCKAL(I) = 0.D0
        ENDDO
      ENDIF
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_BDG_BLOCKAGE
!
!======================================================================
!
!                       ***************************
                        SUBROUTINE GET_BDG_FLOWRATE
!                       ***************************
!
     &( J,SMH,FU,FV,H,U,V,ZF,GRAV,AT,LT,NPOIN,YASMH,YASMO )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief
!
!history  S.E. BOURBAN (EDF R&D)
!+        01/02/2021
!+        V8P3
!+        Initial implementation.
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
      INTEGER, INTENT(IN) :: NPOIN,LT, J
      DOUBLE PRECISION, INTENT(IN) :: AT, GRAV
      DOUBLE PRECISION, INTENT(IN)    :: H(NPOIN),ZF(NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: U(NPOIN),V(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: FU(NPOIN),FV(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: SMH(NPOIN)
      LOGICAL, INTENT(INOUT)          :: YASMH,YASMO
!
      INTEGER JPAIR
      INTEGER JPOIN,KPOIN,WAVE, PU,PD
      DOUBLE PRECISION HU,HD,UU,UD,VU,VD,UVU,UVD, QIJ,WIDTH
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      DO JPAIR = 1,OBS_BDG(J)%GEO%NPAIRS
        WAVE = OBS_BDG(J)%GEO%PAIRS(JPAIR)%WAVE
        IF( WAVE.NE.1 ) CYCLE
!
!       ~~~> UPSTREAM AND DOWNSTREAM LEVELS AND DYNAMIC LOADS
        PU = OBS_BDG(J)%GEO%PAIRS(JPAIR)%PU
        PD = OBS_BDG(J)%GEO%PAIRS(JPAIR)%PD
        JPOIN = OBS_BDG(J)%GEO%IPOIN(PU)
        KPOIN = OBS_BDG(J)%GEO%IPOIN(PD)
!
        HU = GET_OBS_VAR( OBS_BDG(J)%GEO,PU,H,NPOIN ) + ZF(JPOIN)
        HD = GET_OBS_VAR( OBS_BDG(J)%GEO,PD,H,NPOIN ) + ZF(KPOIN)
        UU = GET_OBS_VAR( OBS_BDG(J)%GEO,PU,U,NPOIN )
        VU = GET_OBS_VAR( OBS_BDG(J)%GEO,PU,V,NPOIN )
        UD = GET_OBS_VAR( OBS_BDG(J)%GEO,PD,U,NPOIN )
        VD = GET_OBS_VAR( OBS_BDG(J)%GEO,PD,V,NPOIN )
        UVU = ( UU**2+VU**2 )/( 2.D0*GRAV )
        UVD = ( UD**2+VD**2 )/( 2.D0*GRAV )
!
        YASMH = .TRUE.
        WIDTH = OBS_BDG(J)%GEO%PAIRS(JPAIR)%WIDTH
!
!       ~~~> TARGET DISCHARGE
        QIJ = GET_BDG_HYDRAULICS( AT,LT,GRAV,OBS_BDG(J)%OLAW,
     &            HU,HD,UVU,UVD,OBS_BDG(J)%YS,
     &            OBS_BDG(J)%YD,OBS_BDG(J)%YT,
     &            OBS_BDG(J)%ALPHA,OBS_BDG(J)%GEO%EPAI )
        QIJ = SMOOTH( QIJ, OBS_BDG(J)%GEO%PAIRS(JPAIR)%Q,
     &                OBS_BDG(J)%GEO%PAIRS(JPAIR)%DIMR,
     &                OBS_BDG(J)%GEO%ALAX )
!
!       ~~~> APPLY CHANGES TO THE CONTINUITY SOURCE TERMS
        SMH(JPOIN) = SMH(JPOIN)
     &           - QIJ*WIDTH / OBS_BDG(J)%GEO%SURFAC(PU)
        SMH(KPOIN) = SMH(KPOIN)
     &           + QIJ*WIDTH / OBS_BDG(J)%GEO%SURFAC(PD)
!
!       ~~~> APPLY CHANGES TO THE MOMENTUM SOURCE TERMS
!
      ENDDO ! JPAIR = 1,NPAIRS
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_BDG_FLOWRATE
!
!======================================================================
!
      END MODULE OBS_BRIDGE
