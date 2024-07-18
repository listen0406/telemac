!                 ****************************
                  SUBROUTINE USER_WEI_CONTROLS
!                 ****************************
!
     &( WEI, GRAV,AT,LT,ENTET )
!
!**********************************************************************
! BIEF   V8P4
!**********************************************************************
!
!brief    User subroutine to control the operation of a weir structure
!+          WEI%OLAW      = TYPE OF HYDRAULIC LAW
!+          WEI%GEO%WIDTH = OPEN WIDTH
!+          WEI%YS        = CREST ELEVATION
!+          WEI%DLAW      = LAW OF DISCHARGE COEFFICIENT
!+          WEI%ALPHA     = DISCHARGE COEFFICIENT
!+          WEI%YP        = HEIGHT OF THE WEIR CREST
!+          WEI%THETA     = ANGLE OF V-SHAPED WEIR OPENING
!+          WEI%GAMMA     = ANGLE OF TILTATION
!+          WEI%ALAX      = TIME RELAXATION FACTOR
!+          WEI%NLAX      = NUMBER OF RELAXATION STEPS
!
!history  S.E. BOURBAN (EDF R&D), M.S. TURNBULL (HRW)
!+        20/06/2023
!+        V8P4
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!|   WEI   |<->| STRUCTURAL DEFINITION OF A WEIR
!|   GRAV  |-->| GRAVITY
!|   AT    |-->| CURRENT TIME IN SECOND SINCE THE START OF TIME
!|   LT    |-->| CURRENT TIME ITERATION NUMBER FROM THE START
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
      USE OBS_GEOMETRY, ONLY : OBJ_VARIABLES,S_SMOOTH, T_SMOOTH
      USE OBS_WEIR
      USE OBS_CTRLLOC
      USE OBS_CONTROLS
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(OBJ_WEIR), INTENT(INOUT) :: WEI
      INTEGER, INTENT(IN) :: LT
      LOGICAL, INTENT(IN) :: ENTET
      DOUBLE PRECISION, INTENT(IN) :: GRAV,AT
!
      INTEGER PM,NT
      DOUBLE PRECISION YS,QC,TC,HC,ZFC,UC,VC,EXPOSANT
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      NT = OBS_CTR(1)%GEO%MATES(1)%DIMS
      PM = OBS_CTR(1)%GEO%MATES(1)%PM
!
!      CALL GET_OBS_CONTROLS( QC,'QC       ',AT,OBS_FTS )
!      CALL GET_OBS_CONTROLS( YS,'YS       ',AT,OBS_FTS )
!
!     AVERAGE OVER MATES AROUND CONTROL LOCATION 1
!      HC = S_SMOOTH( PM,WEI%VAR%H,NT,OBS_CTR(1)%GEO )
!      ZFC = S_SMOOTH( PM,WEI%VAR%ZF,NT,OBS_CTR(1)%GEO )
!      UC = S_SMOOTH( PM,WEI%VAR%U,NT,OBS_CTR(1)%GEO )
!      VC = S_SMOOTH( PM,WEI%VAR%V,NT,OBS_CTR(1)%GEO )
!
!     CONTROLED WEIR CREST
!      IF( DABS(YS+1.D0).LT.1.D-5 ) THEN
!        EXPOSANT = 2.D0/3.D0
!        WEI%YS = HC+ZFC + (UC**2+VC**2)/(2.D0*GRAV)
!     &      - ( QC/(0.36D0*SQRT(2.D0*9.81D0)*19.05D0) )**EXPOSANT
!      ELSE
!        WEI%YS = YS
!      ENDIF
!
!     INITIAL STEADY STATE
!      IF( AT.LT.5400.D0 ) WEI%YS = 238.65D0
!
!      IF( ENTET ) THEN
!        WRITE(LU,*) "     USER CREST ELEVATION SET TO ",WEI%YS
!      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
