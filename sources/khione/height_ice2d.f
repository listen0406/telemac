!                    *****************
                  SUBROUTINE HEIGHT_ICE2D
!                    *****************
!
     & (X1,X2,X3,Y1,Y2,Y3,HTEMP)

      IMPLICIT NONE
      DOUBLE PRECISION, INTENT(IN) :: X1,X2,X3,Y1,Y2,Y3
      DOUBLE PRECISION, INTENT(OUT) :: HTEMP

      DOUBLE PRECISION:: A,B,C

      A=Y3-Y2
      B=X2-X3
      C=(X3-X2)*Y2-(Y3-Y2)*X2
      HTEMP=ABS(A*X1+B*Y1+C)/SQRT(A*A+B*B)

      RETURN
      END SUBROUTINE HEIGHT_ICE2D