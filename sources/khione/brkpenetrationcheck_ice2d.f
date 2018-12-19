!                    *****************
                 SUBROUTINE BRKPENETRATIONCHECK_ICE2D
!                    *****************
!
     &(KNP,NSORT,HPX,HPY,XP,YP,NPARELM,NELEM,NODE1,NODE2,NODE3,IDELTA,
     & UPX,UPY,NPOIN,U,V,HW)

      IMPLICIT NONE
      INTEGER, INTENT(IN) :: KNP,NSORT(KNP),NPARELM(KNP),NELEM,NPOIN,
     &                       NODE1(NELEM),NODE2(NELEM),NODE3(NELEM)
      DOUBLE PRECISION, INTENT(IN) :: XP(KNP),YP(KNP),
     &                                HPX(KNP),HPY(KNP),
     &                                U(NPOIN),V(NPOIN),HW(NPOIN)
      DOUBLE PRECISION, INTENT(OUT) :: UPX(KNP),UPY(KNP)
      INTEGER,INTENT(INOUT) :: IDELTA(KNP)
      DOUBLE PRECISION :: CFH,DHX,DHY,XI,YI,HXI,DX,DY,HXJ,HCHK,DIST,
     &                    VIMAG,XJ,YJ
      INTEGER I,J,K,M,NELM,ICHKSTP(KNP),N1,N2,N3,ITURN

      CFH = 2.01
       DO I=1,KNP
          K=NSORT(I)
          ICHKSTP(K)=0
       END DO

      DO 300 I=1,KNP
         K = NSORT(I)
         IF ( IDELTA(K).EQ.2) THEN
            DHX=CFH*HPX(K)
            DHY=CFH*HPY(K)
            XI=XP(K)
            YI=YP(K)
            HXI=HPX(K)

          DO 400 J=1,KNP
            M=NSORT(J)
            NELM = NPARELM(K)
            N1 = NODE1(NELM)
            N2 = NODE2(NELM)
            N3 = NODE3(NELM)
            IF ( IDELTA(M).NE.2) THEN
               IF ( ICHKSTP(M).NE.1) THEN
               XJ=XP(M)
               YJ=YP(M)
               DX=XJ-XI
               IF(DX.GT.DHX) GOTO 300
               DY=ABS(YJ-YI)
               IF(DY.GT.DHY) GOTO 400
               HXJ=HPX(M)
               HCHK=0.5*(HXI+HXJ)
               DIST=SQRT((XI-XJ)**2+(YI-YJ)**2)
               VIMAG = SQRT(UPX(J) * UPX(J) + UPY(J) * UPY(J))
               IF ( DIST.LT.HCHK.AND.VIMAG.LT.0.01)THEN
                    ICHKSTP(M)=1
               ENDIF
             ENDIF
            ENDIF
400       CONTINUE
       ENDIF
300   CONTINUE

      DO K = 1, KNP
        IF(ICHKSTP(K).EQ.1) THEN
            NELM = NPARELM(K)
            CALL UNDERTURNING(ITURN,NELM,NODE1,NODE2,NODE3,NELEM,
     &                        UPX(K),UPY(K),NPOIN,U,V,HW)
            IF(ITURN.NE.1) THEN
                UPX(K)=0
                UPY(K)=0
            ENDIF
        ENDIF
       ENDDO

      RETURN
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      CONTAINS
!
!-----------------------------------------------------------------------
!
        SUBROUTINE UNDERTURNING
     &                        (ITURN,NELM,NODE1,NODE2,NODE3,NELEM,
     &                        UPXK,UPYK,NPOIN,UWAT,VWAT,HW)
        USE DECLARATIONS_KHIONE, ONLY: ICEREGION,CRIFR
        INTEGER, INTENT(IN) :: NELM,NELEM,NPOIN,NODE1(NELEM),
     &                         NODE2(NELEM),NODE3(NELEM)
        INTEGER, INTENT(OUT):: ITURN
        DOUBLE PRECISION,INTENT(IN) :: UWAT(NPOIN),VWAT(NPOIN),
     &                                 HW(NPOIN),UPXK,UPYK

        INTEGER KK,N1,N2,N3
        DOUBLE PRECISION :: UVP,WUVX,WUVY,HWP,WUV,FRW

         ITURN = 0

         N1 = NODE1(NELM)
         N2 = NODE2(NELM)
         N3 = NODE3(NELM)

         KK = 0
         IF (ICEREGION%I(N1).GE.3) KK = KK + 1
         IF (ICEREGION%I(N2).GE.3) KK = KK + 1
         IF (ICEREGION%I(N3).GE.3) KK = KK + 1

         IF ( KK.EQ.0) RETURN

         IF ( KK.EQ.3) THEN
            ITURN = 0
            RETURN
         END IF

          UVP = SQRT(UPXK*UPXK + UPYK*UPYK)

           IF ( ICEREGION%I(N1).LT.3) THEN
              WUVX = UWAT(N1)
              WUVY = VWAT(N1)
              HWP = HW(N1)
           ENDIF

           IF ( ICEREGION%I(N2).LT.3) THEN
              WUVX = UWAT(N2)
              WUVY = VWAT(N2)
              HWP = HW(N2)
           ENDIF

           IF ( ICEREGION%I(N3).LT.3) THEN
              WUVX = UWAT(N3)
              WUVY = VWAT(N3)
              HWP = HW(N3)
           ENDIF

           WUV = SQRT(WUVX*WUVX + WUVY*WUVY)
           FRW = (WUV) / SQRT( 9.81 * HWP)

           IF (FRW.LT.CRIFR) RETURN

           ITURN = 1

!       IF(ITURN.EQ.1) THEN
!               ICV(K) = 1
!              UPX(K) = UPXW(K)
!              UPY(K) = UPXW(K)
!              THIPS(K)=THI0
!              THIPF(K)=THI0F
!              UM(K)= RHOI*AN0*(THI0 + (1-EF)*THI0F)
!              AREAP(K) = SQRT(PM(K)/UM(K))
!
!              DUDXT(K) = 0.
!              DUDYT(K) = 0.0
!              DVDXT(K) = 0.
!              DVDYT(K) = 0.0
!              DUDYDVDXT(K) = 0.
!        ENDIF

        RETURN
        END SUBROUTINE UNDERTURNING
!--------------------------------------------------------------

      END SUBROUTINE BRKPENETRATIONCHECK_ICE2D
