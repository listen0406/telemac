!                    *****************
                  SUBROUTINE PARIMAGES0_ICE2D
!                    *****************
!
     &(KNP,XP,YP,NPARELM,NAPHA,NAPHABM,IPBOOM,PAPHA1,PAPHA2,
     & PARDIS,PAPHABM1,PAPHABM2,PARDISBM,MAXNBP,IKLE,NELEM,NPOIN,XFEM,
     & YFEM)

!      USE DECLARATIONS_KHIONE,ONLY:
      IMPLICIT NONE
      INTEGER,INTENT(IN) :: KNP,NELEM,IKLE(NELEM,3),MAXNBP,NPOIN
      DOUBLE PRECISION,INTENT(IN) :: XP(KNP),YP(KNP)
      INTEGER,INTENT(IN) :: NPARELM(KNP)
      INTEGER,INTENT(INOUT) :: NAPHA(KNP),NAPHABM(KNP,2),IPBOOM(KNP)
      DOUBLE PRECISION,INTENT(IN) :: XFEM(NPOIN),YFEM(NPOIN)
      DOUBLE PRECISION,INTENT(OUT) :: PAPHA1(MAXNBP),PAPHA2(MAXNBP),
     &                                 PARDIS(MAXNBP),PAPHABM1(MAXNBP),
     &                                 PAPHABM2(MAXNBP),PARDISBM(MAXNBP)

      DOUBLE PRECISION:: X0,Y0,PARDS,ALPHA1,ALPHA2,PARDS1,ALPHA11,
     &                   ALPHA12
      INTEGER I,K,NELM,IMG,NBP,NBPBM,IMGBM

!     FIND PARCEL IMAGE INFORMATION AT SOLID BOUNDARIES,BORDER ICE OR
!     SOLID ICE COVER LEADING EDGE,AND BOOMS.
      NBP=0
      NBPBM=0
      DO K = 1,KNP

         NAPHA(K) = 0
         X0 = XP(K)
         Y0 = YP(K)
         NELM=NPARELM(K)

         IMG = 0
         IF (NELM.NE.0) THEN
            CALL LANDIMAGE0_ICE2D(X0,Y0,NELM,IMG,PARDS,ALPHA1,ALPHA2,
     &                             IKLE,NELEM,NPOIN,XFEM,YFEM)
         ENDIF

         IF ( IMG.EQ.1 ) THEN
            NBP=NBP+1
            IF (NBP.GT.MAXNBP) THEN
                WRITE(*,*)  'ERROR...BOUNDARY PARCEL NUMBER > MAXNBP!'
                STOP
            ENDIF
            NAPHA(K)=NBP
            PAPHA1(NBP)=ALPHA1
            PAPHA2(NBP)=ALPHA2
            PARDIS(NBP)=PARDS
!            WRITE(*,*) K,NAPHA(K)
         ENDIF

         DO I=1,2
          NAPHABM(K,I) = 0
         ENDDO

         IPBOOM(K)=0
         CALL BOOMIMAGEOLD_ICE2D(X0,Y0,IMGBM,PARDS1,ALPHA11,ALPHA12)
!         WRITE(*,*) 'BOOM IMAGE',X0,Y0,IMGBM
         IF ( IMGBM.GE.1 ) THEN
            DO I=1,IMGBM
               NBPBM=NBPBM+1
               IF (NBPBM.GT.MAXNBP) THEN
                 WRITE(*,*) 'ERROR...NEAR BOOM PARCEL NUMBER > MAXNBP!'
                 STOP
               ENDIF
               NAPHABM(K,I)=NBPBM
               IPBOOM(K)=-1
               PAPHABM1(NBPBM)=ALPHA11
               PAPHABM2(NBPBM)=ALPHA12
               PARDISBM(NBPBM)=PARDS1

!               WRITE(*,*) 'IMAGE',NAPHABM(K,1),NAPHABM(K,2)
            ENDDO
         ENDIF
      ENDDO

!       DO K = 1,KNP
!         WRITE(*,*) 'IMAGE',K,NAPHABM(K,1),NAPHABM(K,2),NAPHA(K)
!       ENDDO

      RETURN
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      CONTAINS
!
!-----------------------------------------------------------------------
!
        SUBROUTINE LANDIMAGE0_ICE2D
     &          (X0,Y0,NELM,IMG,PARDS,ALPHA1,ALPHA2,IKLE,NELEM,NPOIN,
     &           XFEM,YFEM)
!C-----------------------------------------------------------------
!C	FIND PARCEL IMAGES ON LAND BOUNDARIES OR ICE BOUNDARIES
!----------------------------------------------------------------
        USE DECLARATIONS_KHIONE,ONLY:NSTAR,NEND,ELMHT,NECODE,ALAFAE
        IMPLICIT NONE
        INTEGER,INTENT(IN):: NELM,NELEM,IKLE(NELEM,3),NPOIN
        INTEGER,INTENT(OUT)::IMG
        DOUBLE PRECISION,INTENT(IN) :: X0,Y0,XFEM(NPOIN),YFEM(NPOIN)
        DOUBLE PRECISION,INTENT(OUT) :: PARDS,ALPHA1,ALPHA2
        INTEGER IE,N1,N2,N3
        DOUBLE PRECISION :: BETA,X1,Y1,X2,Y2,X3,Y3,ALPHAW,HTEMP

       ALPHAW=1.0
       IMG = 0
       IE=NELM
       IF (IE.GT.0) THEN
         IF (NECODE(IE).NE.1.AND.NECODE(IE).NE.2
     &      .AND.NECODE(IE).NE.11.AND.NECODE(IE).NE.12) RETURN

         IF (NECODE(IE).EQ.1.OR.NECODE(IE).EQ.11) THEN
            IMG = 1
            BETA=ALAFAE(IE)
            ALPHA1=COS(BETA)
            ALPHA2=SIN(BETA)
            N1=NSTAR(IE)
            IF (N1.LT.3) THEN
               N2=N1+1
            ELSE
               N2=1
            ENDIF

            IF(N2.LT.3) THEN
               N3=N2+1
            ELSE
               N3=1
            ENDIF

            X1 = X0
            Y1 = Y0
            X2 = XFEM(IKLE(IE,N2))
            Y2 = YFEM(IKLE(IE,N2))
            X3 = XFEM(IKLE(IE,N3))
            Y3 = YFEM(IKLE(IE,N3))

            CALL HEIGHT_ICE2D(X1,X2,X3,Y1,Y2,Y3,HTEMP)
            PARDS = ALPHAW*ELMHT(IE)-HTEMP
            IF(PARDS.LT.0.0) PARDS=0.0

         ELSE IF(NECODE(IE).EQ.2.OR.NECODE(IE).EQ.12) THEN
            IMG = 1
            N1=NSTAR(IE)
            N2=NEND(IE)
            X1=X0
            Y1=Y0
            X2 = XFEM(IKLE(IE,N1))
            Y2 = YFEM(IKLE(IE,N1))
            X3 = XFEM(IKLE(IE,N2))
            Y3 = YFEM(IKLE(IE,N2))
            CALL HEIGHT_ICE2D(X1,X2,X3,Y1,Y2,Y3,HTEMP)
            PARDS=HTEMP-(1-ALPHAW)*ELMHT(IE)
            IF(PARDS.LT.0.0) PARDS=0.0
            BETA=ALAFAE(IE)
            ALPHA1=COS(BETA)
            ALPHA2=SIN(BETA)
         END IF
        ENDIF

        RETURN
        END SUBROUTINE LANDIMAGE0_ICE2D

!-----------------------------------------------------------------------
!
        SUBROUTINE BOOMIMAGEOLD_ICE2D
     &          (X3,Y3,IMGBM,PARDS1,ALPHA11,ALPHA12)

        USE DECLARATIONS_KHIONE,ONLY:HPI0,NBM,XBM,YBM
        IMPLICIT NONE
        INTEGER,INTENT(OUT)::IMGBM
        DOUBLE PRECISION,INTENT(IN) :: X3,Y3
        DOUBLE PRECISION,INTENT(OUT) :: PARDS1,ALPHA11,ALPHA12
        INTEGER INP
        DOUBLE PRECISION :: BETA,X1,Y1,X2,Y2,R0,DPR
!C-----------------------------------------------------------------
!C	FIND PARCEL IMAGES ON ICE BOOM
!----------------------------------------------------------------

          DPR = 2.01 * HPI0
          IMGBM = 0
          INP = 0
          IF (NBM .EQ.0)RETURN
          DO I = 1,NBM
            X1 = XBM(1,I)
            Y1 = YBM(1,I)
            X2 = XBM(2,I)
            Y2 = YBM(2,I)
            CALL SQUARECHECKING_ICE2D
     &          (X1,Y1,X2,Y2,X3,Y3,DPR,R0,INP)
            IF (INP.EQ.1) THEN
              IF (R0 .LT.DPR) THEN
                IMGBM = IMGBM + 1
                PARDS1 = R0
                BETA = ATAN2(Y1 - Y2,X1 - X2)
                ALPHA11 = COS(BETA)
                ALPHA12 = SIN(BETA)
              ENDIF
            END IF
          ENDDO

        RETURN
        END SUBROUTINE BOOMIMAGEOLD_ICE2D
!----------------------------------------------------------------

      END SUBROUTINE PARIMAGES0_ICE2D
