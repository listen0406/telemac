!                ****************************
                 SUBROUTINE USER_WEI_CONTROLS
!                ****************************
!
     &( O,VAR, GRAV,AT,LT,ENTET )
!
!**********************************************************************
! BIEF   V8P4
!**********************************************************************
!
!brief    User subroutine to control the operation of a weir structure
!+          O%OLAW      = TYPE OF HYDRAULIC LAW
!+          O%GEO%WIDTH = OPEN WIDTH
!+          O%YS        = CREST ELEVATION
!+          O%DLAW      = LAW OF DISCHARGE COEFFICIENT
!+          O%ALPHA     = DISCHARGE COEFFICIENT
!+          O%YP        = HEIGHT OF THE WEIR CREST
!+          O%THETA     = ANGLE OF V-SHAPED WEIR OPENING
!+          O%GAMMA     = ANGLE OF TILTATION
!+          O%ALAX      = TIME RELAXATION FACTOR
!+          O%NLAX      = NUMBER OF RELAXATION STEPS
!
!history  S.E. BOURBAN (EDF R&D), M.S. TURNBULL (HRW)
!+        20/06/2023
!+        V8P4
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!|   O     |<->| STRUCTURAL DEFINITION OF A WEIR
!|   VAR   |-->| VALUE OF RELEVANT VARIABLES
!|   GRAV  |-->| GRAVITY
!|   AT    |-->| CURRENT TIME IN SECOND SINCE THE START OF TIME
!|   LT    |-->| CURRENT TIME ITERATION NUMBER FROM THE START
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE OBS_GEOMETRY, ONLY : OBJ_VARIABLES,S_SMOOTH, T_SMOOTH
      USE OBSTACLES, ONLY : OBS_FTS,OBS_FHY,GET_OBS_CONTROLS
      USE OBS_WEIR
      USE OBS_CTRLLOC
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(OBJ_WEIR), INTENT(INOUT) :: O
      TYPE(OBJ_VARIABLES), INTENT(IN) :: VAR
      INTEGER, INTENT(IN) :: LT
      LOGICAL, INTENT(IN) :: ENTET
      DOUBLE PRECISION, INTENT(IN) :: GRAV,AT
!
      INTEGER PC,NT
      DOUBLE PRECISION YS,QC,TC,HC,ZFC,UC,VC,EXPOSANT
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      NT = OBS_CTR(1)%GEO%NPOIN
      PC = OBS_CTR(1)%GEO%CTRLS%PC
!
      CALL GET_OBS_CONTROLS( QC,'QC       ',AT,OBS_FTS )
      CALL GET_OBS_CONTROLS( YS,'YS       ',AT,OBS_FTS )
!
!     AVERAGE OVER MATES AROUND CONTROL LOCATION 1
      HC = S_SMOOTH( PC,VAR%H,NT,OBS_CTR(1)%GEO )
      ZFC = S_SMOOTH( PC,VAR%ZF,NT,OBS_CTR(1)%GEO )
      UC = S_SMOOTH( PC,VAR%U,NT,OBS_CTR(1)%GEO )
      VC = S_SMOOTH( PC,VAR%V,NT,OBS_CTR(1)%GEO )
!
!     AVERAGE OVER TIMES
      HC = T_SMOOTH( HC, 0, 'H  ',OBS_CTR(1)%GEO )
      UC = T_SMOOTH( UC, 0, 'U  ',OBS_CTR(1)%GEO )
      VC = T_SMOOTH( VC, 0, 'V  ',OBS_CTR(1)%GEO )
!
!     CONTROLED WEIR CREST
      IF( DABS(YS+1.D0).LT.1.D-5 ) THEN
        EXPOSANT = 2.D0/3.D0
        O%YS = HC+ZFC + (UC**2+VC**2)/(2*GRAV)
     &      - ( QC/(0.36*SQRT(2.D0*9.81)*19.05) )**(EXPOSANT)
      ELSE
        O%YS = YS
      ENDIF
!
!     INITIAL STEADY STATE
      IF( AT.LT.5400.D0 ) O%YS = 238.65
!
      IF( ENTET ) THEN
        WRITE(LU,*) "     USER CREST ELEVATION SET TO ",O%YS
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
