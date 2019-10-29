!                    *****************
                  SUBROUTINE RESETTR_ICE2D
!                    *****************
!
     & (TR,VWXFLX,VWYFLX,SLPB,ITBDF,IQBJB,ANFLX,ISEED)

       USE DECLARATIONS_KHIONE,ONLY: RHOICE,THI0,HPI0,PMI0,TIMICE,DLFLX
       IMPLICIT NONE

       INTEGER, INTENT(IN) :: IQBJB,ITBDF
       INTEGER, INTENT(INOUT) :: ISEED
       DOUBLE PRECISION, INTENT(IN) :: VWXFLX(*),VWYFLX(*),SLPB(*),
     &                                ANFLX(*)
       DOUBLE PRECISION, INTENT(OUT) :: TR(*)
       INTEGER I
       DOUBLE PRECISION :: VWXP,VWYP,ALPHA1,ALPHA2,SNX,SNY,VWN,QI,
     &                     DTR,TUP,TDN,RDM,VSM

      VSM = 1.0E-10

      DO 10 I=1,ITBDF
         VWXP=VWXFLX(I)
         VWYP=VWYFLX(I)
         ALPHA1=-SIN(SLPB(I))
         ALPHA2= COS(SLPB(I))
         SNX=-0.5*HPI0*ALPHA1
         SNY=-0.5*HPI0*ALPHA2
         VWN=-(VWXP*ALPHA1+VWYP*ALPHA2)
         QI=RHOICE*ANFLX(I)*THI0*VWN*DLFLX(I)
         IF (IQBJB.EQ.1) QI=RHOICE*ANFLX(I)
         IF (QI.LT.VSM) GO TO 10
         DTR=PMI0/QI
         TUP=TIMICE+DTR
         TDN=TIMICE-DTR
         IF (TR(I).GT.TUP) THEN
         CALL CRANDU_ICE2D(ISEED,RDM)
            TR(I)=TUP+(RDM-0.5)*DTR
         ELSE IF(TR(I).LT.TDN) THEN
            TR(I)=TDN
         ENDIF
!         WRITE(*,'(A10,10G12.5)') 'RESET',PMI0,QI,ISEED,RDM,I,TR(I)
10	    CONTINUE

       RETURN
       END SUBROUTINE RESETTR_ICE2D
