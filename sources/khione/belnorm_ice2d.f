!                    *****************
                  SUBROUTINE BELNORM_ICE2D
!                    *****************
!
     &(X1,X2,Y1,Y2,ALPHA1,ALPHA2,BETA)

      IMPLICIT NONE
      DOUBLE PRECISION, INTENT(IN) :: X1,X2,Y1,Y2
      DOUBLE PRECISION, INTENT(OUT) :: ALPHA1,ALPHA2,BETA

      DOUBLE PRECISION:: DSX,DSY,PI

      PI  = 4.D0*ATAN(1.D0)
      DSX=X2-X1
      DSY=Y2-Y1
      BETA=ATAN2(DSY,DSX)
      IF(BETA.LT.0.0) BETA=2.0*PI+BETA
      ALPHA1=COS(BETA)
      ALPHA2=SIN(BETA)

      RETURN
      END


