!                    *****************
                  SUBROUTINE PARBOOM_ICE2D
!                    *****************
!
     &(NBM,DWALL,GATE,BMLINELD,THIEMERG,FRNUM1,NBMSP,XBMSP,YBMSP,
     & BMTYPE,THISP,ASIGNP,KNP,NPARELM,THIP,XP,YP,IPBOOM,JSPAN,UPXW,
     & UPYW,HHPK,NAPHABM,NODE1,NODE2,NODE3,NELEM,ETA,NPOIN,XFEM,YFEM,
     & CRIFR,UEROS)

      USE DECLARATIONS_KHIONE,ONLY:HPI0,THI0,ROI,PAPHABM1,PAPHABM2
      IMPLICIT NONE
      INTEGER, INTENT(IN) :: NBM,NBMSP,KNP,BMTYPE,NAPHABM(KNP,2),NELEM,
     &                       NODE1(NELEM),NODE2(NELEM),NODE3(NELEM),
     &                       NPOIN,NPARELM(KNP)
      INTEGER, INTENT(INOUT) :: IPBOOM(KNP)
      DOUBLE PRECISION, INTENT(IN) :: GATE(*),BMLINELD(*),THIEMERG(*),
     &                                THISP(*),ASIGNP(*),CRIFR,UEROS,
     &                                DWALL
      DOUBLE PRECISION, INTENT(IN) :: XBMSP(2,NBMSP),YBMSP(2,NBMSP),
     &                                XP(KNP),YP(KNP),UPXW(KNP),
     &                                THIP(KNP),HHPK(KNP),
     &                                UPYW(KNP),
     &                                ETA(NPOIN),XFEM(NPOIN),YFEM(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) ::FRNUM1(*)
      INTEGER,INTENT(OUT) :: JSPAN(KNP)
      DOUBLE PRECISION :: X1,Y1,X2,Y2,X3,Y3,DPR,BMT,VINW,
     &                    ALABM1,ALABM2,FRW,ETA_P(KNP),BOTTOM_P(KNP),
     &                    A_1,B_1,C_1,D_1,UCRIT,UPS,R0
      INTEGER J,K,INP,NBPBM,K1,K2,K3

!    	CHECK BOOM SUBMERGE OR FLOAT UP.
       DO J=1,NBMSP
           IF ( FRNUM1(J).EQ.8.0) THEN
              BMT=ASIGNP(J)
              IF (BMT.GT.BMLINELD(J))THEN
                 FRNUM1(J)=0.001
              END IF
           END IF
           IF ( FRNUM1(J).LT.1.0.AND.THISP(J).LE.THIEMERG(J)) THEN
              FRNUM1(J)=8.0
           ENDIF
       END DO

      DPR = 2.01 * HPI0
      DO K = 1, KNP
        IF ( IPBOOM(K).EQ.-1) THEN
            NBPBM=NAPHABM(K,1)
            ALABM1=PAPHABM1(NBPBM)
            ALABM2=PAPHABM2(NBPBM)
            VINW=-UPXW(K)*ALABM2+UPYW(K)*ALABM1
            UPS=(UPXW(K)**2+UPYW(K)**2)**0.5
!            WRITE(*,*) K,JSPAN(K),NBMSP
            JSPAN(K) = 0
            X3 = XP(K)
            Y3 = YP(K)
            DO J = 1, NBMSP
               X1 = XBMSP(1,J)
               Y1 = YBMSP(1,J)
               X2 = XBMSP(2,J)
               Y2 = YBMSP(2,J)
               CALL SQUARECHECKING_ICE2D(X1,Y1,X2,Y2,X3,Y3,DPR,R0,INP)
              IF ( INP.EQ.1) THEN
                  JSPAN(K)=J
              ENDIF
            ENDDO

            IF(JSPAN(K).EQ.0) THEN
              GOTO 99
            ENDIF

!	      INITIAL ICE PARCEL PASSING(SUBMERGE) CRITERIA
            IF (THIP(K).LT.(2.0*THI0)) THEN
               IF(BMTYPE.LT.3) THEN
                 ! FOR CURTAIN BOOM = 3, NO PARCELS WILL PASS THE BOOM
                  FRW = ABS(VINW) / SQRT( 9.81 * HHPK(K))
                  IF (FRW.GT.CRIFR) THEN
                      IPBOOM(K) = -3
                  END IF
               END IF
            ELSE
!               ICE THICKNESS >= 2*INITIAL THICKNESS (EROSION CRITERIA)
             K1 = NODE1(NPARELM(K))
             K2 = NODE2(NPARELM(K))
             K3 = NODE3(NPARELM(K))
             A_1=YFEM(K1)*(ETA(K2)-ETA(K3)) +
     &            YFEM(K2)*(ETA(K3)-ETA(K1)) +
     &            YFEM(K3)*(ETA(K1)-ETA(K2))
             B_1=ETA(K1)*(XFEM(K2)-XFEM(K3)) +
     &            ETA(K2)*(XFEM(K3)-XFEM(K1)) +
     &            ETA(K3)*(XFEM(K1)-XFEM(K2))
             C_1=XFEM(K1)*(YFEM(K2)-YFEM(K3)) +
     &            XFEM(K2)*(YFEM(K3)-YFEM(K1)) +
     &            XFEM(K3)*(YFEM(K1)-YFEM(K2))
             D_1=-A_1*XFEM(K1) - B_1*YFEM(K1) - C_1*ETA(K1)
             ETA_P(K)=-(A_1/C_1)*XP(K)-(B_1/C_1)*YP(K)-(D_1/C_1)
             BOTTOM_P(K)=ETA_P(K)-ROI*THIP(K)
   ! INTERPOLATED ELEVATION OF THE
												 ! BOTTOM OF THE PARCEL TK 03_2010
              IF (BMTYPE.EQ.1) THEN ! FIXED GATE
                  IF ( BOTTOM_P(K).LT.GATE(JSPAN(K))) THEN
!	           EROSION CRITERIA
                    UCRIT=UEROS
                    IF (UPS.GE.UCRIT) THEN
                      IPBOOM(K)=-3
                    END IF
                  END IF
              ELSE
!	           EROSION CRITERIA
                  UCRIT=UEROS
                  IF (UPS.GE.UCRIT) THEN
                      IPBOOM(K)=-3
                  END IF
              ENDIF
            ENDIF

            ! update 2017 fbh
            IF ( THIP(K).GT.DWALL) THEN
               IPBOOM(K)=-3
            ENDIF

!	      IF BOOM SUBMERGED
            J=JSPAN(K)
            IF ( J.GT.0.AND.FRNUM1(J).LT.1.0) THEN
              IPBOOM(K)=-2
            END IF
         ENDIF
99	   CONTINUE
      END DO

      RETURN
      END SUBROUTINE PARBOOM_ICE2D
