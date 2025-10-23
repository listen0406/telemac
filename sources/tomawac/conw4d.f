!> @brief COMPUTES THE ADVECTION FIELD.
!!
!! @warning IN THIS CASE THE X AXIS IS VERTICAL ORIENTED UPWARDS AND
!!          THE Y AXIS IS HORIZONTAL ORIENTED TOWARDS THE RIGHT;
!!          TETA IS THE DIRECTION WRT NORTH, CLOCKWISE
!!
!! @param[in,out] CX     ADVECTION FIELD ALONG X(OR PHI)
!! @param[in,out] CY     ADVECTION FIELD ALONG Y(OR LAMBDA)
!! @param[in,out] CT     ADVECTION FIELD ALONG TETA
!! @param[in,out] CF     ADVECTION FIELD ALONG FREQUENCY
!! @param[in]     XK     DISCRETIZED WAVE NUMBER
!! @param[in]     CG     DISCRETIZED GROUP VELOCITY
!! @param[in]     NPOIN2 NUMBER OF POINTS IN 2D MESH
!! @param[in,out] NDIRE  NUMBER OF DIRECTIONS
!! @param[in]     JF     INDEX OF THE FREQUENCY
!! @param[in]     NF     NUMBER OF FREQUENCIES
      SUBROUTINE CONW4D
     &(CX,CY,CT,CF,XK,CG, NPOIN2,NDIRE,JF,NF)
!
      USE DECLARATIONS_TOMAWAC, ONLY : DEUPI,USDPI,SR,RADDEG,GRAVIT,
     &PROINF, SPHE, COSF,TGF,DEPTH,DZHDT,DZY,DZX,FREQ,COSTET,SINTET,
     &   UC,     VC,    DUX,  DUY,   DVX, DVY, TRA01, LIMIT_REF_VEL,
     & DIFFRA, LIMSINH
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_TOMAWAC, EX_CONW4D => CONW4D
      IMPLICIT NONE
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NF,NDIRE,NPOIN2,JF
!
      DOUBLE PRECISION, INTENT(INOUT) :: CX(NPOIN2,NDIRE,NF)
      DOUBLE PRECISION, INTENT(INOUT) :: CY(NPOIN2,NDIRE,NF)
      DOUBLE PRECISION, INTENT(INOUT) :: CT(NPOIN2,NDIRE,NF)
      DOUBLE PRECISION, INTENT(INOUT) :: CF(NPOIN2,NDIRE,NF)
      DOUBLE PRECISION, INTENT(IN)    :: CG(NPOIN2,NF),XK(NPOIN2,NF)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IP,IPOIN
      DOUBLE PRECISION GSQP,SRCF,TFSR,DDDN,LSDUDN,LSDUDS
      DOUBLE PRECISION USGD,DEUKD,TR1,TR2
!
!***********************************************************************
!
      GSQP=GRAVIT/(2.D0*DEUPI)
!
!-----------------------------------------------------------------------
!     INFINITE WATER DEPTH ...
!-----------------------------------------------------------------------
!
      IF(PROINF) THEN
!
!       ----------------------------------------------------------------
!       ... AND IN CARTESIAN COORDINATE SYSTEM
!       ----------------------------------------------------------------
!
        IF(.NOT.SPHE) THEN
!
          DO IP=1,NDIRE
            TR1=GSQP/FREQ(JF)*COSTET(IP)
            TR2=GSQP/FREQ(JF)*SINTET(IP)
            DO IPOIN=1,NPOIN2
              LSDUDN= SINTET(IP)*
     &              (-COSTET(IP)*DVY(IPOIN)-SINTET(IP)*DUY(IPOIN))
     &              + COSTET(IP)*
     &              ( COSTET(IP)*DVX(IPOIN)+SINTET(IP)*DUX(IPOIN))
              LSDUDS= COSTET(IP)*
     &               (COSTET(IP)*DVY(IPOIN)+SINTET(IP)*DUY(IPOIN))
     &              + SINTET(IP)*
     &               (COSTET(IP)*DVX(IPOIN)+SINTET(IP)*DUX(IPOIN))
              CX(IPOIN,IP,JF)=TR2+UC(IPOIN)
              CY(IPOIN,IP,JF)=TR1+VC(IPOIN)
              CT(IPOIN,IP,JF)=-LSDUDN
              CF(IPOIN,IP,JF)=-CG(IPOIN,JF)*XK(IPOIN,JF)*LSDUDS*USDPI
            ENDDO
          ENDDO
!
!       ----------------------------------------------------------------
!       ... AND IN SPHERICAL COORDINATE SYSTEM
!       ----------------------------------------------------------------
!
        ELSE
!
          DO IP=1,NDIRE
            TR1=GSQP/FREQ(JF)*COSTET(IP)
            TR2=GSQP/FREQ(JF)*SINTET(IP)
            DO IPOIN=1,NPOIN2
              SRCF=SR/COSF(IPOIN)
              LSDUDN= SINTET(IP)*SR*
     &               (-COSTET(IP)*DVY(IPOIN)-SINTET(IP)*DUY(IPOIN))
     &               + COSTET(IP)*SRCF*
     &               ( COSTET(IP)*DVX(IPOIN)+SINTET(IP)*DUX(IPOIN))
              LSDUDS= COSTET(IP)*SR*
     &               (COSTET(IP)*DVY(IPOIN)+SINTET(IP)*DUY(IPOIN))
     &              + SINTET(IP)*SRCF*
     &               (COSTET(IP)*DVX(IPOIN)+SINTET(IP)*DUX(IPOIN))
              CX(IPOIN,IP,JF)=(TR2+UC(IPOIN))*RADDEG*SRCF
              CY(IPOIN,IP,JF)=(TR1+VC(IPOIN))*RADDEG*SR
              CT(IPOIN,IP,JF)=TR2*TGF(IPOIN)*SR - LSDUDN*RADDEG
              CF(IPOIN,IP,JF)= - LSDUDS*RADDEG*
     &                        CG(IPOIN,JF)*XK(IPOIN,JF)*USDPI
            ENDDO
          ENDDO
        ENDIF
!
!-----------------------------------------------------------------------
!     FINITE WATER DEPTH ....
!-----------------------------------------------------------------------
!
      ELSE
!
!       ----------------------------------------------------------------
!       ... AND IN CARTESIAN COORDINATE SYSTEM
!       ----------------------------------------------------------------
!
        IF(.NOT.SPHE) THEN
!
          DO IPOIN=1,NPOIN2
            DEUKD=2.D0*XK(IPOIN,JF)*DEPTH(IPOIN)
            IF(DEUKD.GT.LIMSINH) THEN
              TRA01(IPOIN)=0.D0
            ELSE   
              TRA01(IPOIN)=DEUPI*FREQ(JF)/SINH(DEUKD)
            ENDIF   
          ENDDO
!
          DO IP=1,NDIRE
            DO IPOIN=1,NPOIN2
              DDDN=-SINTET(IP)*DZY(IPOIN)+COSTET(IP)*DZX(IPOIN)
              CY(IPOIN,IP,JF)=CG(IPOIN,JF)*COSTET(IP)
              CX(IPOIN,IP,JF)=CG(IPOIN,JF)*SINTET(IP)
              CT(IPOIN,IP,JF)=-TRA01(IPOIN)*DDDN
            ENDDO
          ENDDO
!
          DO IPOIN=1,NPOIN2
            DEUKD=2.D0*XK(IPOIN,JF)*DEPTH(IPOIN)
            IF(DEUKD.GT.LIMSINH) THEN
              TRA01(IPOIN)=0.D0
            ELSE
              TRA01(IPOIN)=XK(IPOIN,JF)*DEUPI*FREQ(JF)/SINH(DEUKD)
            ENDIF
          ENDDO
!
          DO IP=1,NDIRE
            DO IPOIN=1,NPOIN2
              LSDUDN= SINTET(IP)*
     &             (-COSTET(IP)*DVY(IPOIN)-SINTET(IP)*DUY(IPOIN))
     &            + COSTET(IP)*
     &             ( COSTET(IP)*DVX(IPOIN)+SINTET(IP)*DUX(IPOIN))
              LSDUDS= COSTET(IP)*
     &             (COSTET(IP)*DVY(IPOIN)+SINTET(IP)*DUY(IPOIN))
     &            + SINTET(IP)*
     &             (COSTET(IP)*DVX(IPOIN)+SINTET(IP)*DUX(IPOIN))
              USGD=VC(IPOIN)*DZY(IPOIN)+UC(IPOIN)*DZX(IPOIN)
              CX(IPOIN,IP,JF)=CX(IPOIN,IP,JF) + UC(IPOIN)
              CY(IPOIN,IP,JF)=CY(IPOIN,IP,JF) + VC(IPOIN)
              CT(IPOIN,IP,JF)=CT(IPOIN,IP,JF) - LSDUDN
              CF(IPOIN,IP,JF)= (TRA01(IPOIN)*(USGD+DZHDT(IPOIN))
     &               - LSDUDS*CG(IPOIN,JF)*XK(IPOIN,JF))*USDPI
            ENDDO
          ENDDO
!
!       --------------------------------------------------------------
!       ... AND IN SPHERICAL COORDINATE SYSTEM
!       --------------------------------------------------------------
!
        ELSE
!
          DO IPOIN=1,NPOIN2
            DEUKD=2.D0*XK(IPOIN,JF)*DEPTH(IPOIN)
            IF(DEUKD.GT.LIMSINH) THEN
              TRA01(IPOIN) = 0.D0
            ELSE
              TRA01(IPOIN) = DEUPI*FREQ(JF)/SINH(DEUKD)
            ENDIF
          ENDDO
!
          DO IP=1,NDIRE
            DO IPOIN=1,NPOIN2
              SRCF=SR/COSF(IPOIN)
              TFSR=TGF(IPOIN)*SR
              DDDN=-SINTET(IP)*DZY(IPOIN)*SR+COSTET(IP)*DZX(IPOIN)*SRCF
              CY(IPOIN,IP,JF)=(CG(IPOIN,JF)*COSTET(IP))*SR*RADDEG
              CX(IPOIN,IP,JF)=(CG(IPOIN,JF)*SINTET(IP))*SRCF*RADDEG
              CT(IPOIN,IP,JF)=CG(IPOIN,JF)*SINTET(IP)*TFSR
     &                                   -TRA01(IPOIN)*DDDN*RADDEG
            ENDDO
          ENDDO
!
          DO IPOIN=1,NPOIN2
            DEUKD=2.D0*XK(IPOIN,JF)*DEPTH(IPOIN)
            IF(DEUKD.GT.LIMSINH) THEN
              TRA01(IPOIN)=0.D0
            ELSE
              TRA01(IPOIN)=XK(IPOIN,JF)*DEUPI*FREQ(JF)/SINH(DEUKD)
            ENDIF
          ENDDO
!
          DO IP=1,NDIRE
            DO IPOIN=1,NPOIN2
              SRCF=SR/COSF(IPOIN)
              LSDUDN= SINTET(IP)*SR*
     &             (-COSTET(IP)*DVY(IPOIN)-SINTET(IP)*DUY(IPOIN))
     &            + COSTET(IP)*SRCF*
     &             ( COSTET(IP)*DVX(IPOIN)+SINTET(IP)*DUX(IPOIN))
              LSDUDS= COSTET(IP)*SR*
     &             ( COSTET(IP)*DVY(IPOIN)+SINTET(IP)*DUY(IPOIN))
     &            + SINTET(IP)*SRCF*
     &             ( COSTET(IP)*DVX(IPOIN)+SINTET(IP)*DUX(IPOIN))
              USGD=VC(IPOIN)*DZY(IPOIN)*SR
     &            +UC(IPOIN)*DZX(IPOIN)*SRCF
              CY(IPOIN,IP,JF)=CY(IPOIN,IP,JF)+VC(IPOIN)*SR*RADDEG
              CX(IPOIN,IP,JF)=CX(IPOIN,IP,JF)+UC(IPOIN)*SRCF*RADDEG
              CT(IPOIN,IP,JF)=CT(IPOIN,IP,JF)-LSDUDN*RADDEG
              CF(IPOIN,IP,JF)=
     &         (TRA01(IPOIN)*(USGD*RADDEG+DZHDT(IPOIN))
     &        -LSDUDS*RADDEG*CG(IPOIN,JF)*XK(IPOIN,JF))*USDPI
            ENDDO
          ENDDO
!
        ENDIF
!
      ENDIF
      IF (LIMIT_REF_VEL.GT.0.AND.DIFFRA.EQ.0) THEN
        !check for diffraction , is not needed now, because at the moment,
        ! TOMAWAC cannot be run with diffraction and currents combined.
        ! However, it is already implemented, in case this option will be
        ! available
        CALL LIMIT_CELERITY
     &    (NPOIN2,NDIRE,CX(:,:,JF),CY(:,:,JF),CT(:,:,JF),CF(:,:,JF),JF)
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END

