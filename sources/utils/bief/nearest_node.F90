
!                   ***********************
                    SUBROUTINE NEAREST_NODE &
!                   ***********************
!
     (IP,XP,YP,X,Y,NP,NPOIN)
!
!***********************************************************************
! BIEF
!***********************************************************************
!
!>@brief    Inpired on PROXIM routine, 
!           this works for points even outside of the domain
!

!history T SAILLOUR (EU JRC)
!+        10/07/2024
!+        v9.1
!+   Add nearest point interpolation method
!+   (Works also for points outsite the domain)
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param[in,out] IP     index of the nearest node in the mesh
!>@param[in]     XP     x-coordinates of the point
!>@param[in]     YP     y-coordinates of the point
!>@param[in]     X      x-coordinates of the mesh
!>@param[in]     Y      y-coordinates of the mesh
!>@param[in]     NP     number of points to interpolate
!>@param[in]     NPOIN  number of points in the mesh
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF_DEF
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)    :: NP,NPOIN
      INTEGER, INTENT(INOUT) :: IP(NP)
!
      DOUBLE PRECISION, INTENT(IN) :: XP(NP),YP(NP),X(NPOIN),Y(NPOIN)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,ICLOSE,K
      DOUBLE PRECISION X1,Y1,DIST2,D2,XX,YY
!
      INTRINSIC SQRT
!
!-----------------------------------------------------------------------
!
      IF(NP.GT.0) THEN
!
!       LOOP OVER THE OBSERVATION POINTS
!
        DO K=1,NP
          IP(K)=0
          DIST2=HUGE(1.D0)
          XX=-HUGE(1.D0)
          YY=-HUGE(1.D0)
!
!         LOOP ON THE POINTS TO FIND THE NEAREST POINT IN THE (SUB-)DOMAIN:
!
          DO I=1,NPOIN
!           TAKES THE NEAREST NODE
            D2=(XP(K)-X(I))**2+(YP(K)-Y(I))**2
            IF(D2.LT.DIST2) THEN
              IP(K)=I
              XX=X(IP(K))
              YY=Y(IP(K))
              DIST2=D2
            ENDIF
          ENDDO
!
!         IN PARALLEL SEVERAL NEAREST POINTS MAY HAVE BEEN FOUND, 
!         IF A POINT IN THE GLOBAL DOMAIN IS CLOSER THAN IP(K)
!         WE ASSIGN IP(K) = 0
          X1=XX
          Y1=YY
          IF(NCSIZE.GT.1) THEN
            IF(DIST2.EQ.P_MIN(DIST2)) THEN
              X1=XX
              Y1=YY
            ELSE 
              X1=-HUGE(1.D0)
              Y1=-HUGE(1.D0)
              IP(K) = 0
            ENDIF
            X1=P_MAX(X1)
            Y1=P_MAX(Y1)
          ELSE
            X1=YY
            Y1=YY
          ENDIF
          WRITE(LU,*)
          WRITE(LU,*) 'SOURCE POINT ',K,'PUT ON POINT'
          WRITE(LU,*) X1,' AND ',Y1
          D2 = SQRT(P_MIN(DIST2))
          WRITE(LU,*) 'LOCATED AT ',D2,' DEGREES or METERS'
!         LINE FEED FOR THE LISTING
          IF(K.EQ.NP) WRITE(LU,*)
        ENDDO
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE NEAREST_NODE
