!                         ***************
                          MODULE OBS_WEIR
!                         ***************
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
      USE OBS_GEOMETRY, ONLY : OBS_GEO, OBJ_OBSTACLE, OBJ_VARIABLE,
     &                         GET_OBS_VAR
      USE OBS_HYDRAULICS, ONLY : GET_WEI_HYDRAULICS,SMOOTH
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
      TYPE OBJ_WEIR
!
        INTEGER OLAW,DLAW
        DOUBLE PRECISION YS,YP, ALPHA,THETA,GAMMA
!
        INTEGER :: NWORD = 12
        CHARACTER(LEN=32) :: KWORD(12) = (/
     &    'TYPE OF IMPLEMENTATION          ' ,    !  1: GEO%OMSK
     &    'TYPE OF HYDRAULIC LAW           ' ,    !  2: OLAW
     &    'OPEN WIDTH                      ' ,    !  3: GEO%WIDTH
     &    'CREST ELEVATION                 ' ,    !  4: YS
     &    'LAW OF DISCHARGE COEFFICIENT    ' ,    !  5: DLAW
     &    'DISCHARGE COEFFICIENT           ' ,    !  6: ALPHA
     &    'HEIGHT OF THE WEIR CREST        ' ,    !  7: YP
     &    'ANGLE OF V-SHAPED WEIR OPENING  ' ,    !  8: THETA
     &    'ANGLE OF TILTATION              ' ,    !  9: GAMMA
     &    'TIME RELAXATION FACTOR          ' ,    ! 10: GEO%ALAX
     &    'NUMBER OF RELAXATION STEPS      ' ,    ! 11: GEO%NLAX
     &    'DISTANCE OF INFLUENCE           ' /)   ! 12: GEO%EINF
!
        TYPE(OBJ_OBSTACLE) :: GEO
        TYPE(OBJ_VARIABLE) :: VAR
!
      END TYPE OBJ_WEIR
!
!======================================================================
!
!       2) COMMON VARIABLES
!
!     NOTE:
!
!----------------------------------------------------------------------
!
      INTEGER N_WEIRS
      TYPE(OBJ_WEIR), ALLOCATABLE, DIMENSION(:) :: OBS_WEI
!
!======================================================================
!
      CONTAINS
!
!======================================================================
!
!                    ********************************
                     SUBROUTINE READ_FIC_WEI_SETTINGS
!                    ********************************
!
     &( IFIC,I_WEI,IERR )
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
      INTEGER, INTENT(IN) ::  IFIC, I_WEI
      INTEGER, INTENT(INOUT) :: IERR
      INTEGER I, J, K0, K1, K2, K3, K4, K5
!
      CHARACTER*2500 STRING
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!     _________________________________________________________________
!     SET DEFAULT VALUES
!
      OBS_WEI(I_WEI)%GEO%OMSK = 1
      OBS_WEI(I_WEI)%OLAW = 1
      OBS_WEI(I_WEI)%GEO%WIDTH = -1.D0  ! USE THE COMPUTED WIDTH IF < 0
      OBS_WEI(I_WEI)%YS = 0.D0
      OBS_WEI(I_WEI)%DLAW = 1
      OBS_WEI(I_WEI)%ALPHA = 0.6D0      ! WILL BE MULTIPLY BY 2/3 `/2g
      OBS_WEI(I_WEI)%YP = 1.D0          ! IN CASE OLAW.EQ.3
      OBS_WEI(I_WEI)%THETA = 45.D0      ! V-SHAPED OPEN ANGLE
      OBS_WEI(I_WEI)%GAMMA = 0.D0       ! TILTATION ANGLE FROM VERTICAL
      OBS_WEI(I_WEI)%GEO%ALAX = 0.95D0
      OBS_WEI(I_WEI)%GEO%NLAX = 4
      OBS_WEI(I_WEI)%GEO%EINF = 2.D0*OBS_WEI(I_WEI)%GEO%EPAI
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
      DO I = 1,OBS_WEI(I_WEI)%NWORD
        K5 = VERIFY(OBS_WEI(I_WEI)%KWORD(I), ' ', BACK=.TRUE.)
        IF (OBS_WEI(I_WEI)%KWORD(I)(1:K5).EQ.STRING(K1:K2) ) THEN
          J = I
        ENDIF
      END DO
!     _________________________________________________________________
!     SET THE VALUE OF THAT KEYWORD
!
      IF( J.EQ.1 ) THEN
        READ(STRING(K3:K4),*) OBS_WEI(I_WEI)%GEO%OMSK
      ELSEIF( J.EQ.2 ) THEN
        READ(STRING(K3:K4),*) OBS_WEI(I_WEI)%OLAW
      ELSEIF( J.EQ.3 ) THEN
        READ(STRING(K3:K4),*) OBS_WEI(I_WEI)%GEO%WIDTH
      ELSEIF( J.EQ.4 ) THEN
        READ(STRING(K3:K4),*) OBS_WEI(I_WEI)%YS
      ELSEIF( J.EQ.5 ) THEN
        READ(STRING(K3:K4),*) OBS_WEI(I_WEI)%DLAW
      ELSEIF( J.EQ.6 ) THEN
        READ(STRING(K3:K4),*) OBS_WEI(I_WEI)%ALPHA
      ELSEIF( J.EQ.7 ) THEN
        READ(STRING(K3:K4),*) OBS_WEI(I_WEI)%YP
      ELSEIF( J.EQ.8 ) THEN
        READ(STRING(K3:K4),*) OBS_WEI(I_WEI)%THETA
      ELSEIF( J.EQ.9 ) THEN
        READ(STRING(K3:K4),*) OBS_WEI(I_WEI)%GAMMA
      ELSEIF( J.EQ.10 ) THEN
        READ(STRING(K3:K4),*) OBS_WEI(I_WEI)%GEO%ALAX
      ELSEIF( J.EQ.11 ) THEN
        READ(STRING(K3:K4),*) OBS_WEI(I_WEI)%GEO%NLAX
      ELSEIF( J.EQ.12 ) THEN
        READ(STRING(K3:K4),*) OBS_WEI(I_WEI)%GEO%EINF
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
                        SUBROUTINE GET_WEI_BLOCKAGE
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
!     OBS_WEI(J)%GEO%OMSK:
!     1: MASKEL IS MODIFIED ONLY WHERE THE OBSTACLE CROSSES THE MESM
!     3: MASKEL IS MODIFIED WITHIN THE EPAI-ZONE OF THE OBSTACLE
!
!     _________________________________________________________________
!     SIMPLEST MASKING / POROSITY
!
!     USE OF MASKOB
      IF( OBS_WEI(J)%GEO%OMSK.EQ.1 .OR.
     &    OBS_WEI(J)%GEO%OMSK.EQ.3 ) THEN
        DO I = 1,OBS_WEI(J)%GEO%NELMSK
          OBS_WEI(J)%GEO%BLOCKAL(I) = 0.D0
        ENDDO
      ENDIF
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_WEI_BLOCKAGE
!
!======================================================================
!
!                       ***************************
                        SUBROUTINE GET_WEI_FLOWRATE
!                       ***************************
!
     &( J,SMH,FU,FV,H,U,V,ZF,GRAV,AT,LT,NPOIN )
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
!
      INTEGER JPAIR
      INTEGER JPOIN,KPOIN,WAVE, PU,PD
      DOUBLE PRECISION HU,HD,UU,UD,VU,VD,UVU,UVD, QIJ,WIDTH
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!
      DO JPAIR = 1,OBS_WEI(J)%GEO%NPAIRS
        WAVE = OBS_WEI(J)%GEO%PAIRS(JPAIR)%WAVE
        IF( WAVE.NE.1 ) CYCLE
!
!       ~~~> UPSTREAM AND DOWNSTREAM LEVELS AND DYNAMIC LOADS
        PU = OBS_WEI(J)%GEO%PAIRS(JPAIR)%PU
        PD = OBS_WEI(J)%GEO%PAIRS(JPAIR)%PD
!
        HU = OBS_WEI(J)%VAR%H(PU) + OBS_WEI(J)%VAR%ZF(PU)
        HD = OBS_WEI(J)%VAR%H(PD) + OBS_WEI(J)%VAR%ZF(PD)
        UU = OBS_WEI(J)%VAR%U(PU)
        UD = OBS_WEI(J)%VAR%U(PD)
        VU = OBS_WEI(J)%VAR%V(PU)
        VD = OBS_WEI(J)%VAR%V(PD)
        UVU = ( UU**2+VU**2 )/( 2.D0*GRAV )
        UVD = ( UD**2+VD**2 )/( 2.D0*GRAV )
!
        WIDTH = OBS_WEI(J)%GEO%PAIRS(JPAIR)%WIDTH
!
!       ~~~> TARGET DISCHARGE
        QIJ = GET_WEI_HYDRAULICS( AT,LT,GRAV,OBS_WEI(J)%OLAW,
     &            HU,HD,UVU,UVD,OBS_WEI(J)%YS,
     &            OBS_WEI(J)%DLAW,OBS_WEI(J)%ALPHA,
     &            OBS_WEI(J)%GEO%EPAI,OBS_WEI(J)%YP,
     &            OBS_WEI(J)%THETA,OBS_WEI(J)%GAMMA )
        !WRITE(LU,*) JPAIR,HU,HD,OBS_WEI(J)%YS,QIJ
        QIJ = SMOOTH( QIJ, OBS_WEI(J)%GEO%PAIRS(JPAIR)%Q,
     &            OBS_WEI(J)%GEO%PAIRS(JPAIR)%DIMR,
     &            OBS_WEI(J)%GEO%ALAX )
!
!       ~~~> NODE NUMBERS ON THE LOCAL MESH
        JPOIN = OBS_WEI(J)%GEO%IPOIN(PU)
        KPOIN = OBS_WEI(J)%GEO%IPOIN(PD)
!
!       ~~~> APPLY CHANGES TO THE CONTINUITY SOURCE TERMS
        IF( OBS_WEI(J)%GEO%IPID(PU).EQ.IPID ) THEN
           SMH(JPOIN) = SMH(JPOIN)
     &              - QIJ*WIDTH / OBS_WEI(J)%GEO%SURFAC(PU)
        ENDIF
        IF( OBS_WEI(J)%GEO%IPID(PD).EQ.IPID ) THEN
           SMH(KPOIN) = SMH(KPOIN)
     &              + QIJ*WIDTH / OBS_WEI(J)%GEO%SURFAC(PD)
        ENDIF
!
!       ~~~> APPLY CHANGES TO THE MOMENTUM SOURCE TERMS
!
      ENDDO ! JPAIR = 1,NPAIRS
!      CALL PLANTE(1)
!      STOP
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_WEI_FLOWRATE
!
!======================================================================
!
      END MODULE OBS_WEIR
