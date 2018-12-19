!                    *****************
                  SUBROUTINE ICEFLX_ICE2D
!                    *****************
!
     &(MSBD,IBDF,IQBJB,KPBD,KPBD1,NPBD,ANB,QIB,XBFLX,YBFLX,ANFLX,SLPB,
     & VWXFLX
     & ,VWYFLX,DLFLX,ITBDF,KNP,MAXPAR,TR,NSORT,UPX0,UPY0,UPX,EP,HHPK,
     & UPY,XP0,YP0,XP,YP,UM,UM0,ANP,THIP,HPX,HPY,AREAP,NPARELM,PMS,PMF,
     & PM,THIPS,THIPF,THI0P,ICEORGP,ICETYPEP,DUDXT,DVDYT,DUDYDVDXT,SIGXX
     & ,SIGYY,SIGXY,HYDROPR,TISP,TIPP,NPARIN,U,V,H,NPOIN,IIQB,KFLXI,
     & FLXITM,TIMICE,XFEM,YFEM,AIRE,NELEM,ISEED)

      USE DECLARATIONS_KHIONE,ONLY:RHOICE,THI0,THI0F,PMI0,PMI0F,ANMAX,PJ
     &                             ,ROI,EF,GRAVT,HPI0,PHI,AN0
!      USE DECLARATIONS_TELEMAC2D,ONLY :MESH
      IMPLICIT NONE
      INTEGER, INTENT(IN) :: NPBD(*),MSBD,KPBD(*),KPBD1(*),NPOIN,ITBDF,
     &                       IQBJB,MAXPAR,IIQB,IBDF,NELEM
      INTEGER, INTENT(INOUT) :: NPARIN,NSORT(MAXPAR),ICETYPEP(MAXPAR),
     &                         ICEORGP(MAXPAR),NPARELM(MAXPAR),KFLXI,KNP
     &                         ,ISEED
      DOUBLE PRECISION, INTENT(IN) :: ANFLX(*),VWXFLX(*),VWYFLX(*),
     &                                XBFLX(*),YBFLX(*),SLPB(*),
     &                                DLFLX(*),FLXITM(*),U(NPOIN),
     &                                V(NPOIN),H(NPOIN),TIMICE,
     &                                XFEM(NPOIN),YFEM(NPOIN),
     &                                AIRE(NELEM)
      DOUBLE PRECISION, INTENT(INOUT) :: ANB(*),QIB(*),TR(*),XP(MAXPAR),
     & YP(MAXPAR),UPX(MAXPAR),UPY(MAXPAR),HPX(MAXPAR),HPY(MAXPAR),
     & UM(MAXPAR),ANP(MAXPAR),THI0P(MAXPAR),THIPS(MAXPAR),THIPF(MAXPAR),
     & PMS(MAXPAR),PMF(MAXPAR),AREAP(MAXPAR),EP(MAXPAR),TISP(MAXPAR),
     & TIPP(MAXPAR),HHPK(MAXPAR),UM0(MAXPAR),XP0(MAXPAR),YP0(MAXPAR),
     & UPX0(MAXPAR),UPY0(MAXPAR),PM(MAXPAR),DUDXT(MAXPAR),DVDYT(MAXPAR),
     & DUDYDVDXT(MAXPAR),SIGXX(MAXPAR),SIGYY(MAXPAR),SIGXY(MAXPAR),
     & THIP(MAXPAR),HYDROPR(MAXPAR)
      DOUBLE PRECISION :: VWXP,VWYP,ALPHA1,ALPHA2,SNX,SNY,VWN,QI,DTR,RDM
     &                    ,DTI,DRDM,XPTMP,YPTMP,VE_K0,VE_Q,HYDRO_PR,TM,
     &                    VE_PR,VSM
      INTEGER MJ,I,J,NELM,KP

      VSM = 1.0E-10
      IF ( TIMICE .GE. FLXITM(KFLXI).AND.FLXITM(KFLXI).GT.0 ) THEN
         READ(IIQB,*) TM, ( ANB(I),I = 1, IBDF )
         TM=TM*3600
         KFLXI = KFLXI + 1
         CALL SETICEBDFLX_ICE2D(XFEM,YFEM,MSBD,KPBD,KPBD1,NPBD,
     & ANB,QIB,XBFLX,YBFLX,ANFLX,VWXFLX,VWYFLX,ITBDF,U,V,H,IQBJB,
     & SLPB,NPOIN)
         CALL RESETTR_ICE2D(TR,VWXFLX,VWYFLX,SLPB,ITBDF,IQBJB,ANFLX,
     & ISEED)
      ENDIF

      MJ = 0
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
!         WRITE(*,'(10G12.5)') QI,ANFLX(I),THI0,VWN,DLFLX(I)
         IF (QI.LT.VSM) GO TO 10
         DTR=PMI0/QI
         CALL CRANDU_ICE2D(ISEED,RDM)
!         WRITE(*,*) 'DTR',DTR,(0.5+RDM)*DTR,TIMICE,ISEED,RDM
         DTR=(0.5+RDM)*DTR

         DO 15 J=1,99

            IF (KNP.GE.MAXPAR) GO TO 10
            DTI=TIMICE-TR(I)
            CALL CRANDU_ICE2D(ISEED,RDM)
            DRDM=0.9*DLFLX(I)*(RDM-0.5)
            XPTMP=XBFLX(I)+SNX+DTI*VWXP+DRDM*ALPHA2
            YPTMP=YBFLX(I)+SNY+DTI*VWYP-DRDM*ALPHA1
!        WRITE(*,'(A6,10G12.5)')'IFLXT',J,DTI,TIMICE,TR(I),DTR,ISEED,RDM
            IF(DTI.LT.0.0) GO TO 10
            TR(I)=TR(I)+DTR

            CALL NEWPAREL_ICE2D
     &           (XPTMP,YPTMP,NELM,AIRE,NELEM)
            IF (NELM.GT.0) THEN
               KP=KNP+1
               KNP=KP

               IF (KNP.GT.MAXPAR) THEN
                   WRITE(*,*) 'TOTAL PARCEL NUMBER EXCEEDS MAXPAR!'
                  STOP
               ENDIF

               NSORT(KP) = KP
               UPX0(KP) = VWXP
               UPY0(KP) = VWYP
               UPX(KP) = UPX0(KP)
               UPY(KP) = UPY0(KP)

               XP0(KP)=XPTMP
               YP0(KP)=YPTMP
               UM(KP)=RHOICE*AN0*(THI0 + (1-EF)*THI0F)
               UM0(KP)=UM(KP)

               ANP(KP)=AN0 ! ANFLX(I)
               THIP(KP)=THI0 + THI0F
               XP(KP)=XP0(KP)
               YP(KP)=YP0(KP)
               HPX(KP)=HPI0
               HPY(KP)=HPI0

               AREAP(KP) = HPX(KP)*HPY(KP)
               NPARELM(KP)=NELM
               PMS(KP)=PMI0
               PMF(KP)=PMI0F
               PM(KP)=PMI0 + PMI0F
               THIPS(KP)=THI0
               THIPF(KP)=THI0F
               THI0P(KP)=THI0
               EP(KP) = 1.0 - ANP(KP)
               TISP(KP) = 0.0
               TIPP(KP) = 0.0
               HHPK(KP) = 10.0

               ICEORGP(KP) = 0
               ICETYPEP(KP) = 0

               DUDXT(KP) = 0.
               DVDYT(KP) = 0.
               DUDYDVDXT(KP) = 0.

               VE_K0 = 1.0 - SIN(PHI)
               VE_Q  = (ANP(KP)/ANMAX)**PJ
               HYDRO_PR = 0.5*(1.0-ROI)*RHOICE*GRAVT*THIP(KP)*VE_Q
               HYDROPR(KP) = HYDRO_PR
               VE_PR = VE_K0 * HYDRO_PR
               SIGXX(KP) = - VE_PR
               SIGYY(KP) = - VE_PR
               SIGXY(KP) = 0.0
               MJ = MJ + 1
          ENDIF
   15   CONTINUE
   10 CONTINUE

      NPARIN=NPARIN+MJ
      CALL HEAP_ICE2D(XP,KNP,NSORT)

      RETURN
      END SUBROUTINE ICEFLX_ICE2D
