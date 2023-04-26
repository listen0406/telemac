!                         *********************
                          MODULE OBS_HYDRAULICS
!                         *********************
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief    Module containing all subroutines to deal with the
!+        hydraulics of obstacles, also refered to as open-chanel
!+        controlled flow.
!
!history  S.E. BOURBAN (EDF R&D)
!+        01/02/2021
!+        V8P3
!+        Initial implementation. Empirical formulations to be added.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      PRIVATE
      PUBLIC :: GET_WEI_HYDRAULICS,GET_BDG_HYDRAULICS,
     &          GET_CVT_HYDRAULICS, SMOOTH
!
!======================================================================
!
      CONTAINS
!
!======================================================================
!
!                        ***************************
        DOUBLE PRECISION FUNCTION GET_WEI_HYDRAULICS
!                        ***************************
!
     &( AT,LT,GRAV,OLAW,SL1,SL2,LD1,LD2,YS,
     &  DLAW,ALPHA,LENGTH,YP,THETA,GAMMA )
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
!+        Initial implementation. Empirical formulations to be added.
!
!reference
!+        DISCHARGE LAW FOR A SUBMERGED WEIR
!+        ANCIENNEMENT SUBROUTINE LOINOY AUTHORED BY
!+        V. GUINOT (LHF) in 1996
!
!reference
!+        DISCHARGE LAW FOR A UNSUBMERGED WEIR
!+        ANCIENNEMENT SUBROUTINE LOIDEN AUTHORED BY
!+        V. GUINOT (LHF) in 1996
!
!reference
!+        DISCHARGE LAW FOR AN INCLINATED WEIR
!+        ANCIENNEMENT SUBROUTINE LOIDEN AUTHORED BY
!+        C. COULET (ARTELIA), 2013 BASED ON THE CARIMA CODE
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| LT            |-->| CURRENT TIME ITERATION (FROM 0 AT THE START)
!| AT            |-->| CURRENT TIME IN SECOND
!| GRAV          |-->| GRAVITY
!| OLAW          |-->| TYPE OF HYDRAULIC LAW:
!|               |   | 1: STANDART CULVERT
!|               |   | 2: GATED CULVERT
!| YS            |-->| CREST ELEVATION
!| YP            |-->| HEIGHT OF THE WEIR CREST (REHBOCK EQUATION)
!| ALPHA         |-->| DISCHARGE COEFFICIENT
!| LENGTH        |-->| LENGTH OF THE BROAD-CRESTED WEIR
!| THETA         |-->| ANGLE OF THE V-SHAPED WEIR
!| SL1,SL2       |-->| WATER LEVEL ON EITHER SIDE OF THE OBSTACLE
!| LD1,LD2       |-->| DYNAMIC LOAD ON EITHER SIDE OF THE OBSTACLE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
      INTEGER, INTENT(IN) :: LT, OLAW, DLAW
      DOUBLE PRECISION, INTENT(IN) :: AT,GRAV, SL1,SL2,LD1,LD2
      DOUBLE PRECISION, INTENT(IN) :: YS,YP,ALPHA,LENGTH,THETA,GAMMA
!
      DOUBLE PRECISION C,Q,SLUP,SLDW,LDUP,LDDW,CD,PI
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     _________________________________________________________________
!     CHECK ON THE DIRECTION OF THE FLOW
!
      IF( SL1.GE.SL2 ) THEN
!       SL1 IS UPSTREAM
        SLUP = SL1-YS
        SLDW = SL2-YS
        LDUP = LD1
        LDDW = LD2
        C = 1.D0
      ELSE
        SLUP = SL2-YS
        SLDW = SL1-YS
        LDUP = LD2
        LDDW = LD1
        C = -1.D0
      ENDIF
!
!     DEFAULT
      Q = 0.D0
!
      IF( SLUP.GT.0.D0 ) THEN
!     _________________________________________________________________
!     DISCHARGE LAWS FOR WEIR
!
        SELECT CASE(OLAW)
!
!       CLASSIC RECTANGULAR WEIRS ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
          CASE(1:3)   ! SHARP-, BROAD- AND TILT-CRESTED WEIR
!
!           ~~> SHARP-CRESTED WEIR COEFFICIENT
!
            IF( DLAW.EQ.1 ) THEN             ! -> ROUSSE, 1950: CD ~ 0.6
              SLUP = SLUP + LDUP
              CD = ALPHA
!
            ELSEIF( DLAW.EQ.2 ) THEN         ! -> BAZIN, 1
              IF( YP.LT.SLUP ) GOTO 501
              CD = ( 0.6075 + 0.00273375 / SLUP )
     &             * ( 1.D0 + 0.55*( 1.D0 - YS/(SLUP+YS) )**2 )
!
            ELSEIF( DLAW.EQ.3 ) THEN         ! -> BAZIN, 2
              IF( YP.LT.SLUP ) GOTO 501
              SLUP = SLUP + LDUP
              CD = 0.627 + 0.018 * SLUP / YP
!
            ELSEIF( DLAW.EQ.4 ) THEN         ! -> REHBOCK,
              IF( YP.LT.SLUP ) GOTO 501
              SLUP = SLUP + 0.0011
              CD = 0.60345 + 0.0813 * SLUP / YP
!
            ELSEIF( DLAW.EQ.5 ) THEN         ! -> SWISS SIA
              IF( YP.LT.SLUP ) GOTO 501
              CD = 0.615*( 1.D0 + 1.D0 /( 1000*SLUP + 1.6 ) )
     &             * ( 1.D0 + 0.5*( 1.D0 - YS/(SLUP+YS) )**2 )
!
            ENDIF
!
!           ~~> BROAD-CRESTED WEIR CORRECTION -
            IF( OLAW.EQ.2 .AND. LENGTH.GT.SQRT(3.D0) )
     &        CD = CD * LENGTH / SQRT( 3.D0 )
!
!           ~~> TILTED WEIR CORRECTION
            IF( OLAW.EQ.3 )
     &        CD = CD * ( 1.D0 - 0.3902*( THETA/180.D0 ) )
!
!           UNSUBMERGED WEIR
            CD = CD * 2.D0 * SQRT( 2.D0*GRAV ) / 3.D0
            Q =  CD * ( SLUP )**1.5D0
!
!           SUBMERGED WEIR CORRECTION
            IF( SLDW.GE.0.D0 ) THEN
              Q = Q * ( 1.D0 - (SLDW/SLUP)**1.5D0 )**0.385
            ENDIF
!
!       CLASSIC V-SHAPED WEIRS ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
          CASE(4)
            PI = 4.D0 * ATAN( 1.D0 )
!
            IF( DLAW.EQ.1 ) THEN
              SLUP = SLUP + LDUP
              CD = ALPHA
!
            ELSEIF( DLAW.EQ.2 ) THEN         ! -> HEYNDRICKX,
              CD = ( 0.5775 + 0.214/SLUP**1.25 )
     &             * ( 1.D0 + 0.25D0 /
     &                ( TAN(GAMMA*PI/360.D0) * (SLUP+YP)**2 ) )
!
            ELSEIF( DLAW.EQ.3 ) THEN         ! -> CONE,
              CD = ( 0.5746875 + 0.0058125/TAN(GAMMA*PI/360.D0) )
     &        * ( 3.28*SLUP )**( -0.0195/(0.75*TAN(GAMMA*PI/360.D0)) )
!
            ELSEIF( DLAW.EQ.4 ) THEN         ! -> HAGER,
!              CD = ( 1.D0 + 0.66/( TAN(GAMMA*PI/360.D0)*SLUP**1.5 ) )
!     &        * ( 1.D0 + ( TAN(GAMMA*PI/360.D0)*SLUP**2 /
!     &           ( 3.D0*WIDTH*(SLUP+YP) ) )**2 ) / SQRT(3.D0)
!
!            ELSEIF( DLAW.EQ.5 ) THEN         ! ->
!              CD = 0.607165052 - 0.000874466963*THETA + 6.10393334D-6*THETA**2
!     k (ft.) = 0.0144902648 - 0.00033955535 THETA
!              + 3.29819003x10-6 THETA**2
!              - 1.06215442x10-8 THETA**3
!
            ENDIF
!
!           UNSUBMERGED WEIR
            CD = CD * 8.D0 * SQRT( 2.D0*GRAV )
     &        * TAN(THETA*PI/360.D0) / 15.D0
            Q =  CD * ( SLUP )**2.5D0
!
!           SUBMERGED WEIR
!            IF( SLDW.GE.0.D0 ) THEN
!              Q = Q * ( 1.D0 - (SLDW/SLUP)**1.5D0 )**0.385
!            ENDIF
!
!       CLASSIC TRAPEZOIDAL WEIRS ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!          CASE(4)
!
!
!       LAW UNKNOWN ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!        CASE DEFAULT
        END SELECT
      ENDIF
!
      GET_WEI_HYDRAULICS = C*Q
      RETURN
!
 501  CONTINUE
      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE GET_WEI_HYDRAULICS'
      WRITE(LU,*) '    HEIGHT OF THE WEIR CREST IS TOO SMALL FOR'
      WRITE(LU,*) '    LAW OF DICHARGE COEFFICIENT: ',DLAW
      CALL PLANTE(1)
      STOP
!
!----------------------------------------------------------------------
!
      RETURN
      END FUNCTION GET_WEI_HYDRAULICS
!
!======================================================================
!
!                        ***************************
        DOUBLE PRECISION FUNCTION GET_CVT_HYDRAULICS
!                        ***************************
!
     &( AT,LT,GRAV,OLAW,SL1,SL2,LD1,LD2,YS1,YS2,DEPTH,ALPHA )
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
!+        Initial implementation. Empirical formulations to be added.
!
!reference
!+        Discharge laws for culvert, whether submerged or not,
!+          gated or not on either end.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| LT            |-->| CURRENT TIME ITERATION (FROM 0 AT THE START)
!| AT            |-->| CURRENT TIME IN SECOND
!| GRAV          |-->| GRAVITY
!| OLAW          |-->| TYPE OF HYDRAULIC LAW:
!|               |   | 1: STANDART CULVERT
!|               |   | 2: GATED CULVERT
!| YS            |-->| CREST ELEVATION
!| ALPHA         |-->| DISCHARGE COEFFICIENT
!| SL1,SL2       |-->| WATER LEVEL ON EITHER SIDE OF THE OBSTACLE
!| LD1,LD2       |-->| DYNAMIC LOAD ON EITHER SIDE OF THE OBSTACLE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER, INTENT(IN) :: LT, OLAW
      DOUBLE PRECISION, INTENT(IN) :: AT,GRAV
      DOUBLE PRECISION, INTENT(IN) :: SL1,SL2,LD1,LD2
      DOUBLE PRECISION, INTENT(IN) :: YS1,YS2,DEPTH,ALPHA
!
      DOUBLE PRECISION C,Q,SLUP,SLDW,LDUP,LDDW,DH,DY
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     _________________________________________________________________
!     CHECK ON THE DIRECTION OF THE FLOW
!
!      IF( SL1.GE.SL2 ) THEN
!!       SL1 IS UPSTREAM
!        SLUP = SL1-YS1
!        SLDW = SL2-YS2
!        DH = SL1-SL2
!        DY = YS1-YS2
!        LDUP = LD1
!        LDDW = LD2
!        C = 1.D0
!      ELSE
!        SLUP = SL2-YS2
!        SLDW = SL1-YS1
!        DH = SL2-SL1
!        DY = YS2-YS1
!        LDUP = LD2
!        LDDW = LD1
!        C = -1.D0
!      ENDIF
!!
!!     DEFAULT
!      Q = 0.D0
!!
!      IF( SLUP.GT.0.D0 ) THEN
!!     _________________________________________________________________
!!     DISCHARGE LAWS FOR CULVERTS
!!
!        SELECT CASE(OLAW)
!!
!!       CLASSIC CULVERT ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!          CASE(1)
!!
!!           FULL PIPE FLOW
!            IF( SLDW.GE.DEPTH ) THEN
!!
!!             FRICTION LOSS
!              KF = 29.1 * LENGTH * N**2 / ( DEPTH/2.D0 )**( 4.D0/3.D0 )
!!
!!             SUBMERGED ENTRANCE
!              IF( SLUP.GT.DEPTH ) THEN
!                CD = 1.D0 / SQRT( 1.D0 + ALPHA + KF )
!!             UNSUBMERGED ENTRANCE
!              ELSE
!                CD = 1.D0 / SQRT( 1.D0 + 0.36*ALPHA + KF )
!              ENDIF
!!
!              Q = CD * SQRT( 2.D0*GRAV ) * SLUP * ( DH )**0.5D0
!!
!!           ORIFICE FLOW
!            ELSEIF( SLDW.GT.0.D0 .AND. SLUP.GE.DEPTH ) THEN
!!
!!             INCLINAISON IN THE DIRECTION OF THE FLOW
!              IF( DY.GE.0.D0 ) THEN
!                CD = ALPHA * SQRT( 2.D0*GRAV )
!                Q =  CD * SLUP * ( 0.4*SLUP )**0.5
!!
!!             INCLINAISON IN THE OPPOSITE DIRECTION
!              ELSE
!                CD = SQRT( 2.D0*GRAV ) /  SQRT( 1.D0 + ALPHA + KF )
!                IF( SLUP.GT.(DEPTH+YSUP) ) THEN
!                  HE = MIN( SLUP + 0.5D0*DEPTH, DH )
!                ELSE
!                  HE = MIN( 0.5D0*SLUP, DH )
!                ENDIF
!                Q =  CD * SLUP * SQRT( HE )
!!
!              ENDIF
!!
!!           OPEN CHANNEL FLOW
!            ELSE
!
!!
!            ENDIF
!!
!!       OTHER CULVERTS ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!!          CASE(2)
!!
!!
!!       LAW UNKNOWN ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!!        CASE DEFAULT
!        END SELECT
!      ENDIF
!
      GET_CVT_HYDRAULICS = C*Q
!
!----------------------------------------------------------------------
!
      RETURN
      END FUNCTION GET_CVT_HYDRAULICS
!
!======================================================================
!
!                        ***************************
        DOUBLE PRECISION FUNCTION GET_BDG_HYDRAULICS
!                        ***************************
!
     &( AT,LT,GRAV,OLAW,SL1,SL2,LD1,LD2,YS,YD,YT,ALPHA,LENGTH )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief
!
!
!history  S.E. BOURBAN (EDF R&D)
!+        01/02/2021
!+        V8P3
!+        Initial implementation. Empirical formulations to be added.
!
!reference
!+        DISCHARGE LAW FOR
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| LT            |-->| CURRENT TIME ITERATION (FROM 0 AT THE START)
!| AT            |-->| CURRENT TIME IN SECOND
!| GRAV          |-->| GRAVITY
!| OLAW          |-->| TYPE OF HYDRAULIC LAW:
!|               |   | 1: STANDART CULVERT
!|               |   | 2: GATED CULVERT
!| YS            |-->| CREST ELEVATION
!| YD            |-->| UNDER DECKING ELEVATION
!| YT            |-->| ABOVE DECKING ELEVATION
!| ALPHA         |-->| DISCHARGE COEFFICIENT
!| SL1,SL2       |-->| WATER LEVEL ON EITHER SIDE OF THE OBSTACLE
!| LD1,LD2       |-->| DYNAMIC LOAD ON EITHER SIDE OF THE OBSTACLE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
      INTEGER, INTENT(IN) :: LT, OLAW
      DOUBLE PRECISION, INTENT(IN) :: AT,GRAV
      DOUBLE PRECISION, INTENT(IN) :: SL1,SL2,LD1,LD2
      DOUBLE PRECISION, INTENT(IN) :: YS,YD,YT,ALPHA,LENGTH
!
      DOUBLE PRECISION C,Q,SLUP,SLDW,LDUP,LDDW
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     _________________________________________________________________
!     CHECK ON THE DIRECTION OF THE FLOW
!
      IF( SL1.GE.SL2 ) THEN
!       SL1 IS UPSTREAM
        SLUP = SL1-YS
        SLDW = SL2-YS
        LDUP = LD1
        LDDW = LD2
        C = 1.D0
      ELSE
        SLUP = SL2-YS
        SLDW = SL1-YS
        LDUP = LD2
        LDDW = LD1
        C = -1.D0
      ENDIF
!
!     DEFAULT
      Q = 0.D0
!
      IF( SLUP.GT.0.D0 ) THEN
!     _________________________________________________________________
!     DISCHARGE LAWS FOR BRIDGE
!
        SELECT CASE(OLAW)
!
!       CLASSIC BRIDGE ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
          CASE(1)
!
!     ~~>   BRIDGE WORKS LIKE A WEIR
            IF( SLUP.LT.YD ) THEN
!              Q = GET_WEI_HYDRAULICS( AT,LT,GRAV,1,      ! OLAW=1
!     &                    SL1,SL2,LD1,LD2,YS,ALPHA,LENGTH )
!
!     ~~>   BRIDGE WORKS AS A PRESSURED ORIFICE
            ELSEIF( SLUP.LT.YT ) THEN

!     ~~>   ... BOTH A PRESSURED ORIFICE AND A BROAD CRESTED WEIR
            ELSE
!              Q = Q + GET_WEI_HYDRAULICS( AT,LT,GRAV,2,  ! OLAW=2
!     &                    SL1,SL2,LD1,LD2,YS,ALPHA,LENGTH )

            ENDIF
!
!       "INCLINATED" WEIR ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
          CASE(2)
            Q = 0.D0
!
!
!       LAW UNKNOWN ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!        CASE DEFAULT
        END SELECT
      ENDIF
!
      GET_BDG_HYDRAULICS = C*Q
!
!----------------------------------------------------------------------
!
      RETURN
      END FUNCTION GET_BDG_HYDRAULICS
!
!======================================================================
!
!                         ***************
         DOUBLE PRECISION FUNCTION SMOOTH
!                         ***************
!
     &( VADD,VLAX,NLAX,ALAX )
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
      INTEGER, INTENT(IN) :: NLAX
      DOUBLE PRECISION, INTENT(IN)    :: ALAX,VADD
      DOUBLE PRECISION, INTENT(INOUT) :: VLAX(NLAX)
!
      INTEGER I
      DOUBLE PRECISION V,R
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     MOVE ALONG
      DO I = NLAX-1,1,-1
        VLAX(I+1) = VLAX(I)
      ENDDO
      VLAX(1) = VADD
!     _________________________________________________________________
!     2-LEVEL RELAXATION
      IF( NLAX.EQ.2 ) THEN
        VLAX(1) = ( 1.D0 - ALAX )*VLAX(1) + ALAX*VLAX(2)
!     _________________________________________________________________
!     N-LEVEL RELAXATION
      ELSEIF( NLAX.GT.2 ) THEN
        V = 0.D0
        R = 0.D0
        DO I = 1,NLAX
          V = V + VLAX(I) * ( ALAX )**( NLAX-I+1 )
          R = R + ( ALAX )**( NLAX-I+1 )
        ENDDO
        VLAX(1) = V / R
!     _________________________________________________________________
!     ELSE VLAX(1) = VADD
      ENDIF
!
      SMOOTH = VLAX(1)
!
!----------------------------------------------------------------------
!
      RETURN
      END FUNCTION SMOOTH
!
!======================================================================
!
      END MODULE OBS_HYDRAULICS
