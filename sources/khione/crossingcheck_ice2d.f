!                    *****************
                  SUBROUTINE CROSSINGCHECK_ICE2D
!                    *****************
!
     & (X1,Y1,X2,Y2,X3,Y3,X4,Y4,ICROSS)

      IMPLICIT NONE
      DOUBLE PRECISION, INTENT(IN) :: X1,Y1,X2,Y2,X3,Y3,X4,Y4
      INTEGER, INTENT(OUT) :: ICROSS
      DOUBLE PRECISION:: EPS,XMIN1,XMIN2,YMIN1,YMIN2,XMAX1,XMAX2,YMAX1,
     &                   YMAX2,AB,A,B,X,Y,XK34,XK12,R01,R02,R03,R04,R12,
     &                   R34

!     CHECK IF TWO LINE SEGMENTS CROSS (PASSING THROUGH) EACH OTHER.
      EPS = 1.0E-6
      ICROSS = 0

      XMIN1 = AMIN1(X1,X2)
      XMIN2 = AMIN1(X3,X4)
      YMIN1 = AMIN1(Y1,Y2)
      YMIN2 = AMIN1(Y3,Y4)

      XMAX1 = AMAX1(X1,X2)
      XMAX2 = AMAX1(X3,X4)
      YMAX1 = AMAX1(Y1,Y2)
      YMAX2 = AMAX1(Y3,Y4)

      IF ( XMAX1.LT.XMIN2.OR.XMIN1.GT.XMAX2) RETURN
      IF ( YMAX1.LT.YMIN2.OR.YMIN1.GT.YMAX2) RETURN
!---------------------------------------------------------------------

!     CHECK PARALLEL CASE
       AB = ABS ( (X2-X1)*(X4-X3)+(Y2-Y1)*(Y4-Y3) )
       A = SQRT ( (X2-X1)**2+(Y2-Y1)**2 )
       B = SQRT ( (X4-X3)**2+(Y4-Y3)**2 )
       IF ( ABS(AB - A*B) .LT.EPS) RETURN

  !     CHECK TWO SEGMENTS FOR COMMON END NODES
       IF(ABS(X1-X3).LT.EPS.AND.ABS(Y1-Y3).LT.EPS) RETURN
       IF(ABS(X1-X4).LT.EPS.AND.ABS(Y1-Y4).LT.EPS) RETURN
       IF(ABS(X2-X3).LT.EPS.AND.ABS(Y2-Y3).LT.EPS) RETURN
       IF(ABS(X2-X4).LT.EPS.AND.ABS(Y2-Y4).LT.EPS) RETURN

  !   	CALCULATE INTERSECTION POINT
       IF (Y1.EQ.Y2.AND.Y3.EQ.Y4) RETURN
       IF (Y1.EQ.Y2) THEN
          Y=Y1
          XK34=(X4-X3)/(Y4-Y3)
          X=X4-XK34*(Y4-Y)
       ELSE IF(Y3.EQ.Y4) THEN
          Y=Y3
          XK12=(X2-X1)/(Y2-Y1)
          X=X2-XK12*(Y2-Y)
       ELSE
          XK12 = (X2 - X1) / (Y2 - Y1)
          XK34 = (X4 - X3) / (Y4 - Y3)
          A = XK34 - XK12
          B = (XK34 * Y4 - XK12 * Y2) - (X4 - X2)
          IF ( ABS(A).LT.EPS ) RETURN
              Y = B / A
              X = X2 - XK12 * (Y2 - Y)
          END IF
!       	CHECK (X,Y) INSIDE THE SEGMENTS
       R01 = (X - X1) * (X - X1) + (Y - Y1) * (Y - Y1)
       R02 = (X - X2) * (X - X2) + (Y - Y2) * (Y - Y2)
       R03 = (X - X3) * (X - X3) + (Y - Y3) * (Y - Y3)
       R04 = (X - X4) * (X - X4) + (Y - Y4) * (Y - Y4)
       R12 = (X1 - X2) * (X1 - X2) + (Y1 - Y2) * (Y1 - Y2)-1.
       R34 = (X3 - X4) * (X3 - X4) + (Y3 - Y4) * (Y3 - Y4)-1.

       IF (R01.LT.R12.AND.R02.LT.R12.AND.R03.LT.R34.AND.R04.LT.R34) THEN
          ICROSS = 1
       ELSE
          ICROSS = 0
       END IF

      RETURN
      END SUBROUTINE CROSSINGCHECK_ICE2D