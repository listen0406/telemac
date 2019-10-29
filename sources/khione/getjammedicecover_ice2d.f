!                    ************************
                   SUBROUTINE GETJAMMEDICECOVER_ICE2D
!                    ************************
!
     &(NPOIN,UPX,UPY,XP,YP,KNP,ANP,NPARELM,NELEM,NODE1,NODE2,NODE3,
     & ICETYPEP,U,V,H,ICEREGION,THIFEM)

       USE DECLARATIONS_KHIONE, ONLY: VCRFRZ,EF,CRIFR
       IMPLICIT NONE
       INTEGER,INTENT(IN) :: NPOIN,KNP,NELEM,NPARELM(NELEM),
     &                       NODE1(NELEM),NODE2(NELEM),NODE3(NELEM)
       INTEGER,INTENT(INOUT) :: ICETYPEP(KNP),ICEREGION(NPOIN)
       DOUBLE PRECISION,INTENT(IN):: UPX(KNP),UPY(KNP),XP(KNP),YP(KNP)
     &                              ,ANP(KNP),U(NPOIN),V(NPOIN),H(NPOIN)
     &                              ,THIFEM(NPOIN)
       INTEGER K,NEL,N1,N2,N3,I
       DOUBLE PRECISION VCR,VIMAG,TA,ANCR,XT,YT,VWXP,VWYP,HHP,HHP1,DHXP,
     &                  DHYP,FRW,WUVX,WUVY,WUV,HW
       LOGICAL FLAG

       VCR = VCRFRZ
       ANCR = 0.5
!
      DO 10 I = 1, NPOIN
         IF (ICEREGION(I).EQ.5) ICEREGION(I) = 0
 10   CONTINUE

      DO 20 K = 1, KNP
          NEL = NPARELM(K)
          VIMAG = SQRT(UPX(K) * UPX(K) + UPY(K) * UPY(K))
          IF (NEL.GT.0.AND.NEL.LE.NEL) THEN
              NEL = NPARELM(K)
              N1 = NODE1(NEL)
              N2 = NODE2(NEL)
              N3 = NODE3(NEL)
              XT=XP(K)
              YT=YP(K)
              IF (VIMAG.LE.VCRFRZ.AND.ANP(K).GT.ANCR) THEN
                  IF (ICEREGION(N1).LT.3) THEN
                      WUVX = U(N1)
		                    WUVY = V(N1)
		                    HW = AMAX1(H(N1),1.0E-3)
		                    WUV = SQRT(WUVX*WUVX + WUVY*WUVY)
		                    FRW = ABS(WUV) / SQRT( 9.81 * HW)
		                    IF (FRW.LT.CRIFR) THEN
	                          ICEREGION(N1) = 5   ! IK-10-11 - ADDED ICETYPEP=1 TO
	                      ENDIF                   ! MATCH ICEMASSEXCHANGE WITH UC ON
	                 ENDIF
		          	     IF (ICEREGION(N2).LT.3) THEN
                      WUVX = U(N2)
		                    WUVY = V(N2)
		                    HW = AMAX1(H(N2),1.0E-3)
		                    WUV = SQRT(WUVX*WUVX + WUVY*WUVY)
		                    FRW = ABS(WUV) / SQRT( 9.81 * HW)
		                    IF (FRW.LT.CRIFR) THEN
	                          ICEREGION(N2) = 5
	                     ENDIF
	                 ENDIF
	                 IF (ICEREGION(N3).LT.3) THEN
                      WUVX = U(N3)
		                    WUVY = V(N3)
		                    HW = AMAX1(H(N3),1.0E-3)
		                    WUV = SQRT(WUVX*WUVX + WUVY*WUVY)
		                    FRW = ABS(WUV) / SQRT( 9.81 * HW)
		                    IF (FRW.LT.CRIFR) THEN
	                          ICEREGION(N3) = 5
	                      ENDIF
                  ENDIF
              ENDIF
          ENDIF
 20     CONTINUE

      DO 50 I = 1, NPOIN
          WUVX = U(I)
          WUVY = V(I)
          HW = AMAX1(H(I),1.0E-4)
          WUV = SQRT(WUVX*WUVX + WUVY*WUVY)
          FRW = ABS(WUV) / SQRT( 9.81 * HW)
          IF (FRW.GE.CRIFR) THEN
            IF(THIFEM(I).LT.1E-5)     ICEREGION(I) = 0
          ENDIF
 50	  CONTINUE

      RETURN
      END SUBROUTINE GETJAMMEDICECOVER_ICE2D
