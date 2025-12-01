!> @brief ZERO OF PSI-A2 BY NEWTON'S METHOD.
!!
!! @param[in]     X0  INITIAL GUESS
!! @param[in,out] X   FINAL X
!! @param[in,out] NIT NUMBER OF ITERATIONS
!! @param[in]     CA1 INTERMEDIATE ?
!! @param[in]     A2  SECOND TERM
      SUBROUTINE ZEROPSI
     &(X0,X,NIT,CA1,A2)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(INOUT)          :: NIT
      DOUBLE PRECISION, INTENT(IN)    :: X0,A2,CA1
      DOUBLE PRECISION, INTENT(INOUT) :: X
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER NITEPS
!
      DOUBLE PRECISION EPS,EPSX,SQ32,SQ3I
      DOUBLE PRECISION AMPLUS,AMMOINS,PHI1,PHI,DPHIPH3,CAPHI,FDF
!
!-----------------------------------------------------------------------
!
      SQ32=SQRT(1.5D0)
      SQ3I=1.D0/SQRT(3.D0)
      EPS=1.E-12
      EPSX=1.E-12
      NIT=0
      NITEPS=0
      X=X0
!
1     NIT=NIT+1
!
      IF(X.LE.-SQ32) THEN
      X= -SQ32 + EPSX
      NITEPS= NITEPS +1
      ENDIF
      IF(NITEPS.EQ.3) THEN
      X= -SQ32
      GOTO 10
      ENDIF
!
      AMPLUS=MAX(-X,+SQ32)
      AMMOINS=MAX(-X,-SQ32)
!
      PHI1=0.5D0*(AMPLUS+AMMOINS+2.*X)
      PHI = PHI1*SQ3I*(AMPLUS-AMMOINS)
      DPHIPH3 = 1.D0/(3.D0*PHI1)
!
      CAPHI = CA1* PHI**(1.D0/3.D0)
      FDF= (X - 2.D0 - A2 *CAPHI)/(1.D0- DPHIPH3*(X-2.D0))
!
      IF(ABS(FDF).LT.EPS) GOTO 10
      IF(NIT.EQ.20) GOTO 10
!
      X=X-FDF
      GOTO 1
!
10    CONTINUE
!
!-----------------------------------------------------------------------
!
      RETURN
      END
