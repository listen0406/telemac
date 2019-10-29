!                    *****************
                  SUBROUTINE GETAREA_ICE2D
!                    *****************
!
     & (X1, Y1, X2, Y2, X3, Y3,AREA)

      IMPLICIT NONE
      DOUBLE PRECISION, INTENT(IN) :: X1,X2,X3,Y1,Y2,Y3
      DOUBLE PRECISION, INTENT(OUT) :: AREA

      DOUBLE PRECISION:: A1,B1,A2,B2

      A1 = X3 - X2
      B1 = Y2 - Y3
      A2 = X1 - X3
      B2 = Y3 - Y1
      AREA = 0.5 * ( B1 * A2 - B2 * A1 )

      RETURN
      END SUBROUTINE GETAREA_ICE2D