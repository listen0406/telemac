!                    ************************
                   SUBROUTINE ICEFLOES_ICE2D
!                    ************************
!
     &(NPOIN,U,V,H,KNP,ANP,NPARELM,ICEREGION,NELEM,NODE1,NODE2,NODE3,
     & ICETYPEP)

       USE DECLARATIONS_RICE2D, ONLY: CRIFR,ANMAX,ANMAXSKIM
       IMPLICIT NONE
       INTEGER,INTENT(IN) :: NPOIN,KNP,NELEM,NPARELM(NELEM),
     &                       NODE1(NELEM),NODE2(NELEM),NODE3(NELEM),
     &                       ICETYPEP(KNP)
       INTEGER,INTENT(INOUT) :: ICEREGION(NPOIN)
       DOUBLE PRECISION,INTENT(IN):: U(NPOIN),V(NPOIN),H(NPOIN),ANP(KNP)

       INTEGER K,NIE,K1,K2,K3,I
       DOUBLE PRECISION WUVX,WUVY,HW,WUV,FRW,HMIN

       HMIN = 1.0E-4

       DO 10 I = 1, NPOIN
          IF (ICEREGION(I).EQ.1) ICEREGION(I) = 0
  10   CONTINUE

       DO 20 K = 1,KNP
            NIE = NPARELM(K)
            K1 = NODE1(NIE)
            K2 = NODE2(NIE)
            K3 = NODE3(NIE)
          IF(ICETYPEP(K).EQ.1) THEN
               IF (ICEREGION(K1).LT.3) ICEREGION(K1) = 5
               IF (ICEREGION(K2).LT.3) ICEREGION(K2) = 5
               IF (ICEREGION(K3).LT.3) ICEREGION(K3) = 5
              GOTO 20
          ELSE
!            VIMAG = SQRT(UPX(K) * UPX(K) + UPY(K) * UPY(K))
             WUVX = U(K1)
             WUVY = V(K1)
		           HW = H(K1)
             HW = AMAX1(HW,HMIN)
		           WUV = SQRT(WUVX*WUVX + WUVY*WUVY)
		           FRW = ABS(WUV) / SQRT( 9.81 * HW)
		           IF(ICEREGION(K1).LT.2) THEN
		              ICEREGION(K1) = 1
                IF (FRW.GT.CRIFR) THEN
                   IF(ICEREGION(K2).EQ.5.OR.ICEREGION(K3).EQ.5) THEN
	                     ICEREGION(K1) = 0
                   ENDIF
	              ENDIF
	          ENDIF

              WUVX = U(K2)
              WUVY = V(K2)
              HW = H(K2)
              HW = AMAX1(HW,HMIN)
              WUV = SQRT(WUVX*WUVX + WUVY*WUVY)
              FRW = ABS(WUV) / SQRT( 9.81 * HW)
              IF(ICEREGION(K2).LT.2) THEN
                  ICEREGION(K2) = 1
                  IF (FRW.GT.CRIFR) THEN
                     IF(ICEREGION(K1).EQ.5.OR.ICEREGION(K3).EQ.5) THEN
                        ICEREGION(K2) = 0
                     ENDIF
                  ENDIF
               ENDIF

              WUVX = U(K3)
              WUVY = V(K3)
              HW = H(K3)
              HW = AMAX1(HW,HMIN)
              WUV = SQRT(WUVX*WUVX + WUVY*WUVY)
              FRW = ABS(WUV) / SQRT( 9.81 * HW)
              IF(ICEREGION(K3).LT.2) THEN
                  ICEREGION(K3) = 1
                  IF (FRW.GT.CRIFR) THEN
                      IF(ICEREGION(K1).EQ.5.OR.ICEREGION(K2).EQ.5) THEN
                         ICEREGION(K3) = 0
                      ENDIF
                  ENDIF
              ENDIF
          ENDIF
20    CONTINUE

      RETURN
      END SUBROUTINE ICEFLOES_ICE2D