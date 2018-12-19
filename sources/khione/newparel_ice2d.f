!                    *****************
                  SUBROUTINE NEWPAREL_ICE2D
!                    *****************
!
     & (XT,YT,NELM,AIRE,NELEM)

      USE DECLARATIONS_RICE2D,ONLY: A1,A2,A3,B1,B2,B3,C1,C2,C3,NODE1,
     &                              NODE2,NODE3,LINKED,MINGDX,MAXGDX,
     &                              MINGDY,MAXGDY,NDGRID,SGRD,XMIN,YMIN
      IMPLICIT NONE

      INTEGER, INTENT(IN) :: NELEM
      DOUBLE PRECISION, INTENT(IN) :: XT,YT
      DOUBLE PRECISION, INTENT(OUT) :: AIRE(NELEM)
      INTEGER, INTENT(INOUT) :: NELM
      DOUBLE PRECISION:: PHI1,PHI2,PHI3,STEMP
      INTEGER I,NRDT(40),IP,JP,NRND,N1,KK,IE,ICHK

      NELM = 0
      STEMP = 0.5

      IP = INT((XT-XMIN)/SGRD+SIGN(STEMP,XT-XMIN))
      JP = INT((YT-YMIN)/SGRD+SIGN(STEMP,YT-YMIN))

      IF ( IP.LT.MINGDX+1.OR.IP.GT.MAXGDX-1.OR.JP.LT.MINGDY+1.OR.
     &   JP.GT.MAXGDY-1) RETURN

      NRDT(1) = NDGRID(IP,JP)
      NRDT(2)=NDGRID(IP-1,JP)
      NRDT(3)=NDGRID(IP+1,JP)
      NRDT(4)=NDGRID(IP,JP-1)
      NRDT(5)=NDGRID(IP,JP+1)
      NRDT(6)=NDGRID(IP+1,JP+1)
      NRDT(7)=NDGRID(IP-1,JP+1)
      NRDT(8)=NDGRID(IP-1,JP-1)
      NRDT(9)=NDGRID(IP+1,JP-1)

      N1=9
      NRND=0
      DO I=N1,1,-1
        IF (NRDT(I).NE.0) THEN
          NRND=NRDT(I)
        ENDIF
      ENDDO

      IF (NRND.NE.0) THEN
         DO 11 I = 1,10
            IE = LINKED(I,NRND)
            IF (IE.EQ.0) GO TO 11
            IF (NODE1(IE).NE.NRND) THEN
               N1 = N1+1
               NRDT(N1) = NODE1(IE)
            END IF
            IF (NODE2(IE).NE.NRND) THEN
               N1=N1+1
               NRDT(N1)=NODE2(IE)
            END IF
            IF (NODE3(IE).NE.NRND) THEN
               N1=N1+1
               NRDT(N1)=NODE3(IE)
            END IF
   11    CONTINUE
      END IF

      DO 150 KK = 1,N1
         NRND = NRDT(KK)
         IF (NRND.EQ.0) GOTO 150
         DO 110 I = 1,10
            IE = LINKED(I,NRND)
            IF (IE.EQ.0) GOTO 150
            CALL WEIGHT_ICE2D(IE,XT,YT,AIRE,NELEM,A1,A2,A3,B1,B2,B3,C1,
     &         C2,C3,PHI1,PHI2,PHI3,ICHK)
            IF (ICHK.EQ.1) THEN
               NELM=IE
               RETURN
            ENDIF
  110    CONTINUE
  150 CONTINUE

      NELM=0

      RETURN
      END SUBROUTINE NEWPAREL_ICE2D


