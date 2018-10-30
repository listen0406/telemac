!                    ******************************
                     SUBROUTINE USER_CONDIM_SISYPHE
!                    ******************************
!
     & (U      , V       , QU    , QV   , H    , ZF , Z ,
     &  ESOMT  , THETAWR ,  Q    , HWR  , TWR  ,
     &  X      , Y       , NPOIN , AT   , PMAREE)
!
!***********************************************************************
! SISYPHE
!***********************************************************************
!
!brief    USER INITIALISES THE VARIABLES NOT READ FROM THE RESULTS
!+                FILE (REPLACES THE VALUES READ IN THE RESULTS FILE).
!+
!+         IMPOSED VALUES OF :
!+
!+         -  DEPTH-AVERAGED FLOW RATE (X,Y): QU, QV
!+
!+         -  WATER DEPTH:                    H
!+
!+         -  BOTTOM ELEVATION:               ZF
!+
!+         -  FREE SURFACE:                   Z
!+
!+         -  TOTAL BED VOLUTION:             ESOMT
!+
!+         -  FLOW RATE:                      Q
!+
!+         -  WAVE HEIGHT:                    HWR
!+
!+         -  WAVE PERIOD:                    TWR
!+
!+         -  WAVE DIRECTION (WRT OY AXIS):   THETAWR.
!
!warning  USER SUBROUTINE; DOES NOTHING BY DEFAULT
!code
!+     EXAMPLE WITH NO WAVES:
!+
!+     AMPLITUDE = 0
!+     CALL OS('X=0     ',X=HW)
!+     PERIOD = 1 S
!+     CALL OS('X=C     ',X=TW,C=1.D0)
!+     ANGLE = 0
!+     CALL OS('X=0     ',X=THETAW)
!warning  CONDIM_SISYPHE IS CALLED AT EACH TIME STEP IN ORDER TO
!+            IMPOSE A VARIABLE FORCING (TIDAL CURRENT, FOR EXAMPLE)
!warning  IT IS NOT SUFFICIENT TO PRESCRIBE THE FLOW RATE.
!+            THE MAIN VARIABLES ARE NOW THE 2D FLOW VELOCITY FIELD
!+            AND THE FLOW DEPTH
!
!history  E. PELTIER; C. LENORMANT; J.-M. HERVOUET
!+        11/09/95
!+        V5P3
!+
!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| AT             |-->| TIME
!| ESOMT          |<->| TOTAL BED EVOLUTION
!| H              |<->| WATER DEPTH
!| HWR            |<->| WAVE HEIGHT
!| NPOIN          |-->| NUMBER OF 2D POINTS
!| PMAREE         |-->| TIDAL PERIOD
!| Q              |<->| FLOW RATE
!| THETAWR        |<->| WAVE DIRECTION (WRT OY AXIS)
!| TWR            |<->| WAVE PERIOD
!| X,Y            |-->| COORDINATES
!| Z              |<->| FREE SURFACE
!| ZF             |<->| BED ELEVATION
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_SISYPHE, ONLY: HW,TW,THETAW
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)::NPOIN
!
      DOUBLE PRECISION, INTENT(IN):: X(NPOIN),Y(NPOIN)
      DOUBLE PRECISION, INTENT(IN):: AT , PMAREE
! SEDIMENT
      DOUBLE PRECISION, INTENT(INOUT) ::  ZF(NPOIN)
      DOUBLE PRECISION, INTENT (INOUT)::  ESOMT(NPOIN)
! HYDRODYNAMICS
      DOUBLE PRECISION, INTENT(INOUT):: Z(NPOIN) , H(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT):: U(NPOIN) , V(NPOIN)
      DOUBLE PRECISION, INTENT (INOUT)::QU(NPOIN), QV(NPOIN), Q(NPOIN)
! WAVES
      DOUBLE PRECISION, INTENT (INOUT):: HWR(NPOIN) , TWR(NPOIN)
      DOUBLE PRECISION, INTENT (INOUT):: THETAWR(NPOIN)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
!
!-----------------------------------------------------------------------
!
      DO I=1,NPOIN
        Z(I)=10.D0
        ZF(I)=0.D0
        H(I)=Z(I)-ZF(I)
!
!  MODIF JMH : U VARIABLE : CROIT LINEAIREMENT JUSQU'A 10 POUR X=8
!                           REDESCEND ENSUITE
!
        IF(X(I).LT.8.D0) THEN
!         QU(I)=10.D0*X(I)/8.D0
          U(I)=X(I)/8.D0
        ELSE
!         QU(I)=10.D0*(1.D0-(X(I)-8.D0)/8.D0)
          U(I)=1.D0-(X(I)-8.D0)/8.D0
        ENDIF
!       QV(I)=0.D0
        V(I)=0.D0
!       Q(I)=SQRT(QU(I)**2+QV(I)**2)
!
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE
