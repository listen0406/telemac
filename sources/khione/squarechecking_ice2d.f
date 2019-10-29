!                    *****************
                  SUBROUTINE SQUARECHECKING_ICE2D
!                    *****************
!
     & (X1,Y1,X2,Y2,X3,Y3,DPR,R0,INP)

      IMPLICIT NONE
      DOUBLE PRECISION, INTENT(IN) :: X1,X2,X3,Y1,Y2,Y3,DPR
      DOUBLE PRECISION, INTENT(OUT) :: R0
      INTEGER, INTENT(OUT) :: INP

      DOUBLE PRECISION:: COS1,COS2,AREAT,XH,YH,XK

!----------------------------------------------------------------------
!	CHECK IF (X3,Y3) ON THE LEFT OF (X1,Y1)--(X2,Y2) WITHIN DIST. DPR
!-----------------------------------------------------------------------

      INP = 0
      COS1 = (X3 - X1) * (X2 - X1) + (Y3 - Y1) * (Y2 - Y1)
      COS2 = (X3 - X2) * (X1 - X2) + (Y3 - Y2) * (Y1 - Y2)
      CALL GETAREA_ICE2D(X3,Y3,X1,Y1,X2,Y2,AREAT)
      IF((COS1.GE.0.0).AND.(COS2.GE.0.0).AND.(AREAT.GT.0.0)) THEN
        IF ( Y1.EQ.Y2 ) THEN
            YH = Y1
            XH = X3
        ELSE
            XK = (X1 - X2) / (Y1 - Y2)
            YH = (Y3 + XK*XK*Y1 + XK * (X3-X1))/(XK*XK + 1)
            XH = X1 + XK * (YH - Y1)
        ENDIF
        R0 = SQRT( (X3 - XH) * (X3 - XH) + (Y3 - YH) * (Y3 - YH) )
        IF (R0.LE.DPR) THEN
           INP = 1
        ENDIF
      ENDIF

      RETURN
      END SUBROUTINE SQUARECHECKING_ICE2D