!                 *****************************
                  SUBROUTINE SETICEBDFLX_ICE2D
!                 ****************************
!
     &(X,Y,MSBD,KPBD,KPBD1,NPBD,ANB,QIB,XBFLX,YBFLX,ANFLX,VWXFLX,VWYFLX,
     & ITBDF,U,V,H,IQBJB,SLPB,NPOIN)
!
!***********************************************************************
! KHIONE                                                          V8P0
!***********************************************************************
!
!brief    
!+
!history  S.E.BOURBAN (HRW)
!+        14/06/2017
!+        V7P3
!+  
!+  
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| X,Y           |<--| 
!| MSBD          |<--| 
!| KPBD,KPBD1    |<--| 
!| NPBD          |-->| 
!| ANB           |-->|  
!| QIB           |<--| 
!| XBFLX,YBFLX   |<--| 
!| ANFLX         |<--| 
!| VWXFLX,VWYFLX |<--| 
!| ITBDF         |<--| 
!| U,V           |-->| 
!| H             |-->|  
!| IQBJB         |<--| 
!| SLPB          |<--| 
!| NPOIN         |-->|
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER         ,INTENT(IN   ):: NPBD(*),MSBD,KPBD(*),KPBD1(*)
      INTEGER         ,INTENT(IN   ):: NPOIN,IQBJB
      INTEGER         ,INTENT(INOUT):: ITBDF
      DOUBLE PRECISION,INTENT(IN   ):: X(NPOIN),Y(NPOIN),U(NPOIN)
      DOUBLE PRECISION,INTENT(IN   ):: V(NPOIN),H(NPOIN)
      DOUBLE PRECISION,INTENT(IN   ):: ANB(*),QIB(*),XBFLX(*),YBFLX(*)
      DOUBLE PRECISION,INTENT(IN   ):: SLPB(*)
      DOUBLE PRECISION,INTENT(INOUT):: ANFLX(*),VWXFLX(*),VWYFLX(*)
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER,PARAMETER :: NDV = 200
      DOUBLE PRECISION :: DDS0,DDS,DXY,DS1,VWXK1,VWXK2,VWYK1,VWYK2,RATIO
      DOUBLE PRECISION :: ALPHA1,ALPHA2,VSM,TFAC
      DOUBLE PRECISION :: ANBSB(NDV),VWXSB(NDV),VWYSB(NDV),FAC(NDV)
      INTEGER I,J,J1,K,K1,K2,IB,IE,N,NTOT
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      ITBDF = 0
      IB = 1
      VSM = 1.0E-10
      DO 10 K = 1,MSBD
        IE = IB + KPBD(K) - 1
        DDS0 = 0.0
        DO I = IB+1,IE
          K1 = NPBD(I-1)
          K2 = NPBD(I)
          DXY = (X(K1)-X(K2))**2.0
     &        + (Y(K1)-Y(K2))**2.0
          DDS0 = DDS0 + SQRT(DXY)
        ENDDO
        DDS = DDS0/FLOAT(NDV)
        J1 = 0
        NTOT = 0

        DO 20 I = IB+1,IE
          K1 = NPBD(I-1)
          K2 = NPBD(I)
          VWXK1 = U(K1)
          VWYK1 = V(K1)
          VWXK2 = U(K2)
          VWYK2 = V(K2)
          DS1 = SQRT((X(K1)-X(K2))**2+(Y(K1)-Y(K2))**2)
          N = NINT(DS1/DDS)
          IF(I.EQ.IE) THEN
            N = NDV - NTOT
          ENDIF
          NTOT = NTOT + N
          DO 30 J = 1,N
            J1 = J1 + 1
            RATIO = FLOAT(J)/FLOAT(N)
            ANBSB(J1) = ANB(I-1) + (ANB(I)-ANB(I-1))*RATIO
            VWXSB(J1) = VWXK1 + (VWXK2-VWXK1)*RATIO
            VWYSB(J1) = VWYK1 + (VWYK2-VWYK1)*RATIO
            ALPHA1=-SIN(SLPB(I))
            ALPHA2= COS(SLPB(I))
            FAC(J1)=AMAX1(ABS(VWXSB(J1)*ALPHA1+VWYSB(J1)*ALPHA2),VSM)
30        CONTINUE
20      CONTINUE

        TFAC = 0.0
        DO 40 I=1,KPBD1(K)
          ITBDF = ITBDF + 1
          DS1=SQRT((XBFLX(ITBDF)-X(NPBD(IB)))**2+
     &         (YBFLX(ITBDF)-Y(NPBD(IB)))**2)
          N = NINT(DS1/DDS)
          VWXFLX(ITBDF) = VWXSB(N)
          VWYFLX(ITBDF) = VWYSB(N)
          IF(IQBJB.EQ.0) THEN
            ANFLX(ITBDF)=ANBSB(N)
          ELSE
            ANFLX(ITBDF) = FAC(N)
            TFAC = TFAC + FAC(N)
          ENDIF
40      CONTINUE

       IF (IQBJB.EQ.1) THEN
          DO 41 I = ITBDF-KPBD1(K)+1,ITBDF
            RATIO=ANFLX(I)/TFAC
            ANFLX(I)=QIB(K)*RATIO
41        CONTINUE
       ENDIF

        IB = IE + 1
10    CONTINUE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      RETURN
      END SUBROUTINE SETICEBDFLX_ICE2D
