!                    *****************
                  SUBROUTINE FORBOOM_ICE2D
!                    *****************
!
     &(NBMSP,XBMSP,YBMSP,KNP,XP,YP,NSORT,IPBOOM,HPX,HPY,JSPAN,SIGXX,
     & SIGYY,SIGXY,THIP,ANP,THISP,ASIGNP,FRNUM1)

      IMPLICIT NONE
      INTEGER, INTENT(IN) :: NBMSP,KNP,IPBOOM(KNP),JSPAN(KNP),NSORT(KNP)
      DOUBLE PRECISION, INTENT(IN) :: XBMSP(2,NBMSP),YBMSP(2,NBMSP),
     &                                FRNUM1(NBMSP),ANP(KNP),THIP(KNP),
     &                                XP(KNP),YP(KNP),HPX(KNP),HPY(KNP),
     &                                SIGXX(KNP),SIGYY(KNP),SIGXY(KNP)
      DOUBLE PRECISION,INTENT(OUT) :: THISP(NBMSP),ASIGNP(NBMSP)
      DOUBLE PRECISION :: CFH,IP,XI,YI,SUMW,SUMXX,SUMYY,SUMXY,SUMTHI,
     &                    SUMANP,XJ,YJ,DPX,DPY,DX,RR,SIGXXB,SIGYYB,
     &                    SIGXYB,ANPSP,X1,X2,Y1,Y2,CNX,CNY,BML,STRESSN
      INTEGER I,J,NXT

!    	CALCULATE THE FORCE ON THE BOOM
      CFH = 2.51
      IP = 1.0
      DO 11 J=1,NBMSP

         XI = 0.5 * (XBMSP(1,J) + XBMSP(2,J))
         YI = 0.5 * (YBMSP(1,J) + YBMSP(2,J))

         SUMW = 0
         SUMXX = 0
         SUMYY = 0
         SUMXY = 0
         SUMTHI = 0
         SUMANP = 0

         DO 120 I=1,KNP
            NXT=NSORT(I)
            IF (IPBOOM(NXT).LE.-1) THEN
                 XJ=XP(NXT)
                 YJ=YP(NXT)
                 DPX = CFH * HPX(NXT)
                 DPY = CFH * HPY(NXT)

              IF(J.EQ.JSPAN(NXT)) THEN
                DX=XI-XJ
                IF(DX.GT.DPX) GOTO 120
                IF(DX.LT.-DPX) GOTO 130
                IF(ABS(YI-YJ).GT.DPY) GOTO 120

                RR= ((XJ - XI)**2+(YJ-YI)**2)**IP
                IF (RR.GT.0.0001) THEN
                   SUMW = SUMW + 1./RR
                   SUMXX = SUMXX + 1.*SIGXX(NXT)/RR
                   SUMYY = SUMYY + 1.*SIGYY(NXT)/RR
                   SUMXY = SUMXY + 1.*SIGXY(NXT)/RR
                   SUMTHI = SUMTHI + 1.* THIP(NXT)/RR
                   SUMANP = SUMANP + 1.* ANP(NXT)/RR
                ENDIF
              ENDIF
            ENDIF
  120    CONTINUE
  130    CONTINUE
         IF (SUMW.EQ.0) THEN
             SIGXXB = 0.0
             SIGYYB = 0.0
             SIGXYB = 0.0
             THISP(J) = 0
             ANPSP = 0
         ELSE
            SIGXXB = SUMXX/SUMW
            SIGYYB = SUMYY/SUMW
            SIGXYB = SUMXY/SUMW
            THISP(J) = SUMTHI/SUMW
            ANPSP = SUMANP/SUMW
         END IF

          X1 = XBMSP(1,J)
          Y1 = YBMSP(1,J)
          X2 = XBMSP(2,J)
          Y2 = YBMSP(2,J)
          BML=((X1-X2)**2+(Y1-Y2)**2)**0.5
          CNX=(Y2-Y1)/BML
          CNY=(X1-X2)/BML
         STRESSN = SIGXXB * CNX**2+ SIGYYB * CNY**2
     &                  + 2.*SIGXYB*CNX*CNY
         ASIGNP(J) = -STRESSN * THISP(J) * ANPSP
         
        IF(FRNUM1(J).LT.1.0) ASIGNP(J) = 0.

   11 CONTINUE


      RETURN
      END SUBROUTINE FORBOOM_ICE2D