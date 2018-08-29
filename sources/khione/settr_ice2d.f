!                    *****************
                  SUBROUTINE SETTR_ICE2D
!                    *****************
!
     & (TR,VWXFLX,VWYFLX,SLPB,ITBDF,IQBJB,ANFLX,ISEED)

       USE DECLARATIONS_RICE2D, ONLY: RHOICE,THI0,HPI0,PMI0,TIMICE,DLFLX
       IMPLICIT NONE

       INTEGER, INTENT(IN) :: IQBJB,ITBDF
       INTEGER, INTENT(INOUT) :: ISEED
       DOUBLE PRECISION, INTENT(IN) :: VWXFLX(*),VWYFLX(*),SLPB(*),
     &                                ANFLX(*)
       DOUBLE PRECISION, INTENT(OUT) :: TR(*)
       INTEGER I
       DOUBLE PRECISION :: VWXP,VWYP,ALPHA1,ALPHA2,SNX,SNY,VWN,QI,
     &                     DTR,RDM,VSM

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
         IF (QI.GT.VSM) THEN
          DTR=PMI0/QI
          CALL CRANDU_ICE2D(ISEED,RDM)
            DTR= RDM*DTR
            TR(I)=TIMICE+DTR
         ELSE
          TR(I)=1.0E10
         ENDIF
10	    CONTINUE

       RETURN
       END SUBROUTINE SETTR_ICE2D