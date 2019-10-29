!                    *****************
              SUBROUTINE PARCELNEWPOSITION_ICE2D
!                    *****************
!
     &(XP,YP,XP0,YP0,KNP,UPX,UPY,UPX0,UPY0,NAPHABM,
     & NAPHA,NPARELM,NPARELM0,NECODE,NELEM,NPOUT,NPAROUT,TMN,IKLE,NSTAR,
     & NEND,ALAFAE,NPOIN,ALAFAN,AIRE)

      USE BIEF
      USE DECLARATIONS_KHIONE,ONLY: PAPHA1,PAPHA2
!      USE DECLARATIONS_TELEMAC2D,ONLY :MESH
      IMPLICIT NONE
      INTEGER, INTENT(IN) :: KNP,NELEM,NPOIN,IKLE(NELEM,3),NSTAR(NELEM),
     &                       NEND(NELEM)
      INTEGER, INTENT(INOUT) :: NPAROUT,NPOUT(KNP),NPARELM(KNP),
     &                          NPARELM0(KNP)
      INTEGER, INTENT(IN) :: NAPHABM(KNP,2),NAPHA(KNP),NECODE(NELEM)
      DOUBLE PRECISION, INTENT(IN) :: TMN,
     &                                ALAFAE(NELEM),ALAFAN(NPOIN),
     &                                AIRE(NELEM)
      DOUBLE PRECISION, INTENT(INOUT) :: XP0(KNP),YP0(KNP),XP(KNP),
     &                                   YP(KNP),UPX(KNP),
     &                                   UPY(KNP),UPX0(KNP),UPY0(KNP)
      DOUBLE PRECISION:: ALPHA1,ALPHA2,UPPX,UPPY,VTP,
     &                   VNP,XPL,YPL,XPD,YPD,XT,YT
      INTEGER K,KN,KNBM_1,KNBM_2,NELM,NIE

      DO K=1,KNP
         NPARELM0(K)=NPARELM(K)
      END DO

      CALL PARSINEL_ICE2D(XP,YP,KNP,NPARELM,AIRE,NELEM)

      DO 700 K = 1 , KNP
         IF (XP(K).EQ.-100000.0) GO TO 700
            NELM=NPARELM(K)
            IF (NELM.GT.0) THEN
               NIE=NECODE(NELM)
            ELSE
               NIE=0
            END IF
!C	IF PARCEL IN THE DOMAIN, SKIP TREATMENT
            IF(NELM.GT.0.AND.NIE.GT.0) GO TO 710
!C	ELSE IF PARCEL IS NOT IN THE DOMAIN..
!	NORMAL FLOW OUT AT OUTFLOW BOUNDARY, OR INFLOW BOUNDARY
            IF (NPOUT(K).EQ.4.OR.NPOUT(K).EQ.3) THEN
               XP(K)=-100000.0
               NPAROUT=NPAROUT+1
               NPOUT(K)=0
               GO TO 700
            END IF
!	FOR PARCEL RUN OUT OF LAND BOUNDARY, TAKE IT BACK
            XPL=XP0(K)
            YPL=YP0(K)
            KN=NAPHA(K)
            IF(KN.EQ.0) GO TO 710
            KNBM_1 = NAPHABM(K,1)
            KNBM_2 = NAPHABM(K,2)
            IF (KNBM_1.GT.0) GO TO 610
            IF (KNBM_2.GT.0) GO TO 610

            ALPHA1=PAPHA1(KN)
            ALPHA2=PAPHA2(KN)
            UPPX=(UPX(K)+UPX0(K))*0.5
            UPPY=(UPY(K)+UPY0(K))*0.5
            VTP= UPPX*ALPHA1+UPPY*ALPHA2
            VNP=-UPPX*ALPHA2+UPPY*ALPHA1
            IF (VNP.LT.0.0) THEN
               UPX(K)= VTP*ALPHA1-VNP*ALPHA2
               UPY(K)= VTP*ALPHA2+VNP*ALPHA1
            ELSE
               UPX(K)= VTP*ALPHA1
               UPY(K)=VTP*ALPHA2
            ENDIF
            XPD=XPL+UPX(K)*TMN
            YPD=YPL+UPY(K)*TMN
            XP(K)=XPD
            YP(K)=YPD
            NELM=NPARELM0(K)

            XT=XPD
            YT=YPD
            CALL OLDPAREL_ICE2D(XT,YT,NELM,AIRE,NELEM)

            NPARELM(K)=NELM
            IF (NELM.GT.0) THEN
               NIE=NECODE(NELM)
            ELSE
               NIE=0
            END IF
            IF (NELM.GT.0.AND.NIE.GT.0) GO TO 710
!C..TRY AGAIN
            NELM=NPARELM0(K)
            CALL PARNORM_ICE2D(NPOIN,NELM,NELEM,IKLE,ALPHA1,ALPHA2,VTP,
     &                         NECODE,NSTAR,NEND,ALAFAE,ALAFAN)
            VTP= UPPX*ALPHA1+UPPY*ALPHA2
            UPX(K)= VTP*ALPHA1
            UPY(K)=VTP*ALPHA2
            XPD=XPL+UPX(K)*TMN
            YPD=YPL+UPY(K)*TMN
            XP(K)=XPD
            YP(K)=YPD

		          XT=XPD
	           YT=YPD
            CALL OLDPAREL_ICE2D(XT,YT,NELM,AIRE,NELEM)
            NPARELM(K)=NELM
            IF (NELM.GT.0) THEN
               NIE=NECODE(NELM)
            ELSE
               NIE=0
            END IF
            IF(NELM.GT.0.AND.NIE.GT.0) GO TO 710
!	MOVE AWAY FROM BOUNDARY
            VTP=0
            VNP=-UPPX*ALPHA2+UPPY*ALPHA1
            IF (VNP.LT.0.0) THEN
              UPX(K)= VTP*ALPHA1-VNP*ALPHA2
              UPY(K)= VTP*ALPHA2+VNP*ALPHA1
            ELSE
              VNP=-VNP*0.1
              UPX(K)= VTP*ALPHA1-VNP*ALPHA2
              UPY(K)= VTP*ALPHA2+VNP*ALPHA1
            ENDIF
            XPD=XPL+UPX(K)*TMN
            YPD=YPL+UPY(K)*TMN
            XP(K)=XPD
            YP(K)=YPD
            NELM=NPARELM0(K)

            XT=XPD
            YT=YPD
            CALL OLDPAREL_ICE2D(XT,YT,NELM,AIRE,NELEM)
            NPARELM(K)=NELM
            IF(NELM.GT.0) THEN
              NIE=NECODE(NELM)
            ELSE
              NIE=0
            END IF
            IF(NELM.GT.0.AND.NIE.GT.0) GO TO 710
!C	PARCEL STOPPED
  610       XP(K)=XP0(K)
            YP(K)=YP0(K)
            UPX(K)= 0.0
            UPY(K)= 0.0
            UPX0(K)= 0.0
            UPY0(K)= 0.0
            NPARELM(K)=NPARELM0(K)
  710	      CONTINUE
  700 CONTINUE

      DO K=1,KNP
        XP0(K)=XP(K)
        YP0(K)=YP(K)
      END DO

      RETURN
      END SUBROUTINE PARCELNEWPOSITION_ICE2D
