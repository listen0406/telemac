!                    ***************
                 SUBROUTINE UNDERCOVERTRANSPORT_ICE2D
!                    ***************
!
     &(NPOIN,UNFS,UNVP,UNQP,CV,THETA1,THETA0,VBB,BETA1,ANFEM,
     & XFEM,YFEM,U,V,H,UNFORML,TIOUT,TIWX,TIWY,UNUXP,UNUYP,CNIEND,CHESTR
     & ,UNPSIZE,VBUN,HICE,TW,AT,AIRE,IF_UNTRAN,UNQIC,CLMP,NELEM,
     & NODE1,NODE2,NODE3,A1,A2,A3,B1,B2,B3,HUN,UNQBC,IUQBC,NUQSEC,KUNPD,
     & NUNQP,UNDTM,ADPL,UNTHETAC,MAXFRO)

      USE BIEF
      USE DECLARATIONS_RICE2D, ONLY:EF,IUNDT,IUND,TINUN
      IMPLICIT NONE

      INTEGER, INTENT(IN) :: NPOIN,NELEM,NODE1(NELEM),NODE2(NELEM),
     &                       NODE3(NELEM),NUNQP(MAXFRO),KUNPD(MAXFRO),
     &                       NUQSEC,IUQBC,MAXFRO
      INTEGER, INTENT(INOUT) :: IF_UNTRAN(NPOIN)
      DOUBLE PRECISION, INTENT(IN) :: A1(NELEM),A2(NELEM),A3(NELEM),
     & B1(NELEM),B2(NELEM),B3(NELEM),
     & CLMP(NPOIN),VBUN,UNPSIZE,TW(NPOIN),TIWX(NPOIN),TIWY(NPOIN),
     & HICE(NPOIN),XFEM(NPOIN),YFEM(NPOIN),U(NPOIN),V(NPOIN),H(NPOIN),
     & ANFEM(NPOIN),AT,CV(NPOIN),CNIEND(NPOIN),CHESTR(NPOIN),AIRE(NELEM)
     & ,ADPL,UNTHETAC
      DOUBLE PRECISION, INTENT(OUT) :: TIOUT(NPOIN),THETA1(NPOIN),
     & THETA0(NPOIN),UNQIC(NPOIN),UNQP(NPOIN),UNFS(NPOIN),
     & UNUXP(NPOIN),UNUYP(NPOIN),UNFORML(NPOIN),
     & VBB(NPOIN),BETA1(NPOIN),UNQBC(MAXFRO,MAXFRO),
     & UNDTM(MAXFRO),UNVP(NPOIN),HUN(NPOIN)

      INTEGER I,NT,NTT
      DOUBLE PRECISION HUNMIN,UNS,UNTM,DEP,ERO,CVMIN,UNDQ,AVG_UNQIC,
     &                 AVG_UNQP,CV1,HUF0,DETHF,HUF1,UNQI(NPOIN)

      HUNMIN = 1.0E-4
      UNS = 1 - EF
      CVMIN = 1.0E-5
      UNTM = TINUN/FLOAT(IUND)
      NT = IUND

!      WRITE(*,'(10G12.5)') AT,UNQP(20),UNQIC(20)
      DO 20 NTT = 1,NT
           CALL UNCAPACITY
     &          (VBUN,UNPSIZE,THETA1,THETA0,VBB,BETA1,IF_UNTRAN,UNQIC,
     &           UNQP,UNVP,UNFORML,TW,U,V,H,XFEM,YFEM,TIOUT,TIWX,TIWY,
     &           UNUXP,UNUYP,HICE,NPOIN,UNTM,CNIEND,CHESTR,UNTHETAC)

           CALL UNIFBC(NPOIN,IUQBC,NUQSEC,KUNPD,NUNQP,UNQBC,UNQP,
     &                    UNQIC,UNVP,UNDTM,IUNDT,MAXFRO)

           CALL UNDERCOVERTRANSPORT
     &          (NPOIN,UNVP,UNFS,UNQP,UNTM,CLMP,NELEM,NODE1,NODE2,NODE3,
     &           A1,A2,A3,B1,B2,B3,UNUXP,UNUYP,UNQIC,HUN,HUNMIN,UNFORML,
     &           AIRE)

           DO 30 I = 1,NPOIN
                UNQI(I) = UNFS(I)*UNVP(I)     ! UNFS = Q/UF
                UNQP(I) = UNQI(I)   ! TRANSPORT RATE CACULATION
                IF(UNQP(I).LT.0) THEN
                   UNQP(I) = 0.0
                ENDIF
30		       CONTINUE

           CALL UNIFBC(NPOIN,IUQBC,NUQSEC,KUNPD,NUNQP,UNQBC,UNQP,
     &                    UNQIC,UNVP,UNDTM,IUNDT,MAXFRO)

           DO 40 I = 1,NPOIN
                AVG_UNQP = UNQP(I)
                AVG_UNQIC = UNQIC(I)
                CV1 = CV(I)
                HUF0 = HUN(I)
                IF(HUN(I).LT.HUNMIN.OR.UNQP(I).LT.1E-5) THEN
                    AVG_UNQIC = MIN(AVG_UNQP,AVG_UNQIC)  ! ONLY ALLOWS DEPOSITION
                ENDIF
                UNDQ = AVG_UNQP - AVG_UNQIC

                IF(IF_UNTRAN(I).EQ.1) THEN
                   IF(CV1.LT.CVMIN) THEN
                     THETA1(I) = 0.0
                     THETA0(I) = 0.0
                     VBB(I) = 0.00
                     BETA1(I) = 0.0
                   ELSE
                     THETA1(I) = 1.0
                     THETA0(I) = 1.0
                     VBB(I) = 0.05
                     BETA1(I) = 0.0
                   ENDIF

                   DEP = THETA1(I)*VBB(I)*CV1*ANFEM(I) +
     &                    THETA0(I)*VBB(I)*CV1*(1.0 - ANFEM(I))
                   ERO = BETA1(I)*HUF0*(1.0 - EF)*ANFEM(I)
                   DETHF = UNTM/UNS*(DEP-ERO + UNDQ/UNFORML(I))
                ELSE
                   DEP = 0.0
                   ERO = 0.0
                   UNDQ = 0.0
                   DETHF = 0.0
                ENDIF

                HUF1 = HUF0 + DETHF

                IF(HUF1.LT.0) THEN
!                   UNDZDT(I) = UNDZDT(I)+(HUF0+UNTM/UNSOLID*(DEP-ERO))
                   HUN(I) = 0.
                ELSE
                  HUN(I) = HUF1
                ENDIF

40		   CONTINUE
20	   CONTINUE

      RETURN

!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      CONTAINS
!
!-----------------------------------------------------------------------
!
        SUBROUTINE UNCAPACITY
     &          (VBUN,UNPSIZE,THETA1,THETA0,VBB,BETA1,IF_UNTRAN,UNQIC,
     &           UNQP,UNVP,UNFORML,TW,U,V,H,XFEM,YFEM,TIOUT,TIWX,TIWY,
     &           UNUXP,UNUYP,HICE,NPOIN,UNTM,CNIEND,CHESTR,UNTHETAC)

        USE DECLARATIONS_RICE2D,ONLY: ROI,GRAVT,RHOW
        IMPLICIT NONE
        INTEGER, INTENT(IN) :: NPOIN
        INTEGER, INTENT(INOUT) :: IF_UNTRAN(NPOIN)
        DOUBLE PRECISION,INTENT(IN) :: VBUN,UNPSIZE,TW(NPOIN),
     &                                 TIWX(NPOIN),TIWY(NPOIN),
     &                                 HICE(NPOIN),
     &                                CNIEND(NPOIN),CHESTR(NPOIN),
     &                                 XFEM(NPOIN),YFEM(NPOIN),U(NPOIN),
     &                                 V(NPOIN),H(NPOIN),UNTM,UNTHETAC
       DOUBLE PRECISION,INTENT(OUT) :: THETA1(NPOIN),THETA0(NPOIN),
     &                                    VBB(NPOIN),BETA1(NPOIN),
     &                                    UNQIC(NPOIN),UNQP(NPOIN),
     &                                    UNUXP(NPOIN),UNUYP(NPOIN),
     &                                    TIOUT(NPOIN),UNFORML(NPOIN),
     &                                    UNVP(NPOIN)
        DOUBLE PRECISION :: VIS,VWXP,VWYP,WS2,WS1,X1,Y1,HHP,US,US2,
     &                      UNDSTAR,USC2,USP2,T,UNT,CNIC,S,R,
     &                      UNTHETA,UNCTHETAC,UNTHETAP,HMIN

        HMIN = 1.0E-4

        DO 20 I = 1,NPOIN
          IF(H(I).LT.HMIN) THEN
             THETA1(I) = 0.0
             THETA0(I) = 0.0
             VBB(I) = 0.00
             BETA1(I) = 0.0
            IF(IF_UNTRAN(I).GE.1) THEN
              IF_UNTRAN(I) = 2
            ELSE
              IF_UNTRAN(I) = 0
            ENDIF
          ENDIF

          IF(IF_UNTRAN(I).EQ.2.AND.H(I).GE.HMIN) THEN
             IF_UNTRAN(I) = 1
             THETA1(I) = 0.0
             THETA0(I) = 0.0
             VBB(I) = 0.00
             BETA1(I) = 0.0
          ENDIF

          IF(IF_UNTRAN(I).NE.1) THEN
              UNQIC(I) = 0.
              UNQP(I) = UNQIC(I)
              UNVP(I) = 0.0
              UNFORML(I) = 1.0
              THETA1(I) = 0.0
              THETA0(I) = 0.0
              VBB(I) = 0.00
              BETA1(I) = 0.0
              GOTO 20
          ENDIF

          VIS = 0.00002414*10**(247.8/(TW(I)+133.15))/RHOW
          VWXP = U(I)
          VWYP = V(I)
          WS2 = VWXP*VWXP + VWYP*VWYP   ! WATER VELOCITY^2
          WS1 = SQRT(WS2)   ! WATER VELOCITY

          X1 = XFEM(I)
          Y1 = YFEM(I)
          HHP = AMAX1(H(I),HMIN)
          UNFORML(I) = ADPL
          IF(UNFORML(I).EQ.999) THEN
             UNFORML(I) = 7.3*HHP ! ADPL ! 7.3*AMAX1(DICE(I),0.01)
          ENDIF

          TIOUT(I) = SQRT(TIWX(I)**2.0 + TIWY(I)**2.0)
          US = SQRT(TIOUT(I))
          UNDSTAR = UNPSIZE*(((1-ROI)*GRAVT/(VIS*VIS))**0.33333)
          UNTHETA = (US*US)/((1-ROI)*GRAVT*UNPSIZE)

           IF(UNDSTAR.GT.150) THEN
               UNCTHETAC = 0.055
           ELSEIF(UNDSTAR.GT.20) THEN
               UNCTHETAC = 0.013*UNDSTAR**0.29
           ELSEIF(UNDSTAR.GT.10) THEN
               UNCTHETAC = 0.040*UNDSTAR**(-0.10)
           ELSEIF(UNDSTAR.GT.4) THEN
               UNCTHETAC = 0.140*UNDSTAR**(-0.64)
           ELSE
               UNCTHETAC = 0.240*UNDSTAR**(-1.00)
           ENDIF

           USC2 = UNCTHETAC*(1-ROI)*GRAVT*UNPSIZE
           USP2 = US*US

          IF(USP2.GT.USC2) THEN
             T = (USP2-USC2)/USC2
             UNT = 1.64*(T**0.5)*((1-ROI)*GRAVT*UNPSIZE)**0.5  ! FRAZIL VELOCITY
          ELSE
             UNT = 0.0
          ENDIF
          UNVP(I) = UNT ! FRAZIL VELOCITY
          IF(UNFORML(I).EQ.0) THEN
             IF(UNT.GT.0.0) THEN
               UNFORML(I) = UNT**UNTM
             ELSE
               UNFORML(I) = 1.0
             ENDIF
          ENDIF

          IF(WS1.LT.1E-6) THEN
              UNUXP(I) = 0.0
              UNUYP(I) = 1.0
          ELSE
             UNUXP(I) = VWXP/WS1     ! Q_IFX DIRECTION X
             UNUYP(I) = VWYP/WS1     ! Q_IFY DIRECTION Y
          ENDIF

          CNIC =(CNIEND(I)**1.5 / 2.0 + CHESTR(I)**1.5 / 2.0)**(2.0/3.0)
          S = WS2 * CNIC * CNIC / (HHP / 2.0)**(4.0/3.0)
          R = HICE(I) ! HHP / (1 + (CHESTR(I)/CNIEND(I)) ** 1.5 )
          US2 = GRAVT * R * S ! ICE COVER SHEAR VELOCITY   US2 = TIOUT(I)
          UNTHETAP = US2 / (GRAVT * UNPSIZE * (1 - ROI))

          IF (UNTHETAP .GT. UNTHETAC) THEN
              UNQIC(I) = 5.487*(UNTHETAP-UNTHETAC)**1.5*UNPSIZE*VBUN
          ELSE
              UNQIC(I) = 0.0
          END IF
  20    CONTINUE

        RETURN
        END SUBROUTINE UNCAPACITY
!---------------------------------------------------------

        SUBROUTINE UNIFBC
     &                   (NPOIN,IUQBC,NUQSEC,KUNPD,NUNQP,UNQBC,UNQP,
     &                    UNQIC,UNVP,UNDTM,IUNDT,MAXFRO)

        IMPLICIT NONE
        INTEGER, INTENT(INOUT) :: IUNDT
        INTEGER, INTENT(IN) :: MAXFRO,IUQBC,NUQSEC,NPOIN,NUNQP(MAXFRO),
     &                         KUNPD(MAXFRO)
        DOUBLE PRECISION,INTENT(IN) :: UNQIC(NPOIN),UNQBC(MAXFRO,MAXFRO)
     &                                ,UNDTM(MAXFRO),UNVP(NPOIN)
        DOUBLE PRECISION,INTENT(OUT) :: UNQP(NPOIN)
        INTEGER :: I,J,K,NBC

         K = 0
         DO I = 1,NUQSEC
                DO J = 1,KUNPD(I)
                  K = K + 1
                  NBC = NUNQP(K)
                  IF(IUQBC.EQ.0) THEN
                    UNQP(NBC) = UNQIC(NBC)
                  ELSE
                    IF(AT.LE.UNDTM(IUNDT+1)) THEN
                        UNQP(NBC) = UNQBC(IUNDT,J)
                    ELSE
  10                    IUNDT = IUNDT + 1
                        IF(AT.GT.UNDTM(IUNDT+1)) THEN
                           GOTO 10
                        ELSE
                          UNQP(NBC) = UNQBC(IUNDT,J)
                        ENDIF
                    ENDIF
                  ENDIF
                ENDDO

             IF(UNVP(NBC).GT.0) THEN
               UNFS(NBC) = UNQP(NBC)/UNVP(NBC)
             ENDIF
         ENDDO

        RETURN
        END SUBROUTINE UNIFBC
!---------------------------------------------------------

        SUBROUTINE UNDERCOVERTRANSPORT
     &          (NPOIN,UNVP,UNFS,UNQP,UNTM,CLMP,NELEM,NODE1,NODE2,NODE3,
     &           A1,A2,A3,B1,B2,B3,UNUXP,UNUYP,
     &           UNQIC,HUN,HUNMIN,UNFORML,AIRE)

        IMPLICIT NONE
        INTEGER, INTENT(IN) :: NPOIN,NELEM,NODE1(NELEM),NODE2(NELEM),
     &                       NODE3(NELEM)
        DOUBLE PRECISION,INTENT(IN) :: UNVP(NPOIN),UNQP(NPOIN),
     &                                 CLMP(NPOIN),UNTM,A1(NELEM),
     &                                 A2(NELEM),A3(NELEM),
     &                      B1(NELEM),B2(NELEM),B3(NELEM),AIRE(NELEM),
     &      UNFORML(NPOIN),HUN(NPOIN),UNQIC(NPOIN),HUNMIN
        DOUBLE PRECISION,INTENT(OUT) :: UNFS(NPOIN),
     &                                  UNUXP(NPOIN),UNUYP(NPOIN)
        DOUBLE PRECISION :: UNRK1(NPOIN),UNRK2(NPOIN),UNRK3(NPOIN),
     &                      UNRK4(NPOIN),UNFSB(NPOIN),UNSUM_RK

        DO I = 1,NPOIN
          UNFSB(I) = 0.0
          IF(UNVP(I).GT.0.0) THEN
            ! BEDLOAD VELOCITY
              UNFS(I) = UNQP(I)/UNVP(I)
              ! TRANSPORT RATE/FRAZIL VELOCITY
          ELSE
              UNFS(I) = 0.0
          ENDIF

        ENDDO

        CALL UNDERCOVERTRANSPORTRK4
     &          (NELEM,NODE1,NODE2,NODE3,A1,A2,A3,B1,B2,B3,UNUXP,UNUYP,
     &           UNQP,UNQIC,HUN,HUNMIN,UNFORML,UNFSB,AIRE)

        DO 31 I = 1,NPOIN
          UNRK1(I) = UNFSB(I)*CLMP(I)*UNTM
!          WRITE(*,'(I6,10F12.6)') I,UNRK1(I),UNFSB(I),UNQP(I),UNFS(I),
!     &                            UNVP(I)
          UNFSB(I) = 0.0
!          UNFS0(I) = UNFS(I) + 0.5*UNRK1_BED(I)
  31    CONTINUE

        CALL UNDERCOVERTRANSPORTRK4
     &          (NELEM,NODE1,NODE2,NODE3,A1,A2,A3,B1,B2,B3,UNUXP,UNUYP,
     &           UNQP,UNQIC,HUN,HUNMIN,UNFORML,UNFSB,AIRE)

        DO 32 I = 1,NPOIN
          UNRK2(I) = UNFSB(I)*CLMP(I)*UNTM
          UNFSB(I) = 0.0
!          UNFS0(I) = UNFS(I) + 0.5*UNRK2_BED(I)
  32    CONTINUE

        CALL UNDERCOVERTRANSPORTRK4
     &          (NELEM,NODE1,NODE2,NODE3,A1,A2,A3,B1,B2,B3,UNUXP,UNUYP,
     &           UNQP,UNQIC,HUN,HUNMIN,UNFORML,UNFSB,AIRE)

        DO 33 I = 1,NPOIN
          UNRK3(I) = UNFSB(I)*CLMP(I)*UNTM
          UNFSB(I) = 0.0
!          UNFS0(I) = UNFS(I) + UNRK3_BED(I)
  33    CONTINUE

        CALL UNDERCOVERTRANSPORTRK4
     &          (NELEM,NODE1,NODE2,NODE3,A1,A2,A3,B1,B2,B3,UNUXP,UNUYP,
     &           UNQP,UNQIC,HUN,HUNMIN,UNFORML,UNFSB,AIRE)

        DO 34 I = 1,NPOIN
            UNRK4(I) = UNFSB(I)*CLMP(I)*UNTM
            UNFSB(I) = 0.0
            UNSUM_RK = UNRK1(I)+2*UNRK2(I)+2*UNRK3(I)
     &                 +UNRK4(I)
            UNFS(I) = UNFS(I) + UNSUM_RK/6.0
  34    CONTINUE

        RETURN
        END SUBROUTINE UNDERCOVERTRANSPORT
!---------------------------------------------------------

!---------------------------------------------------------

        SUBROUTINE UNDERCOVERTRANSPORTRK4
     &          (NELEM,NODE1,NODE2,NODE3,A1,A2,A3,B1,B2,B3,UNUXP,UNUYP,
     &           UNQP,UNQIC,HUN,HUNMIN,UNFORML,UNFSB,AIRE)

        IMPLICIT NONE
        INTEGER I,K1,K2,K3
        INTEGER, INTENT(IN):: NELEM,NODE1(NELEM),NODE2(NELEM),
     &                        NODE3(NELEM)
        DOUBLE PRECISION,INTENT(IN) ::A1(NELEM),A2(NELEM),A3(NELEM),
     &      B1(NELEM),B2(NELEM),B3(NELEM),
     &      HUN(NPOIN),UNFORML(NPOIN),
     &      UNUXP(NPOIN),UNUYP(NPOIN),UNQP(NPOIN),UNQIC(NPOIN),
     &      AIRE(NELEM),HUNMIN
        DOUBLE PRECISION,INTENT(INOUT) :: UNFSB(NPOIN)
        DOUBLE PRECISION :: AI1,AI2,AI3,BI1,BI2,BI3,ALPHABX1,ALPHABX2,
     &                      ALPHABX3,ALPHABY1,ALPHABY2,ALPHABY3,QB1,QB2,
     &                      QB3,QBC1,QBC2,QBC3,UNQMIN1,UNQMIN2,UNQMIN3,
     &                      QBX1,QBX2,QBX3,QBY1,QBY2,QBY3,BUS,AUS,A3I,
     &                      CU1,CU2,CU3,UNFSB0

       DO 10 I = 1,NELEM

           AI1 = A1(I)
           AI2 = A2(I)
           AI3 = A3(I)

           BI1 = B1(I)
           BI2 = B2(I)
           BI3 = B3(I)

           K1 = NODE1(I)
           K2 = NODE2(I)
           K3 = NODE3(I)

           ALPHABX1 = UNUXP(K1)
           ALPHABX2 = UNUXP(K2)
           ALPHABX3 = UNUXP(K3)

           ALPHABY1 = UNUYP(K1)
           ALPHABY2 = UNUYP(K2)
           ALPHABY3 = UNUYP(K3)

           QB1 = UNQP(K1)
           QB2 = UNQP(K2)
           QB3 = UNQP(K3)

           QBC1 = UNQIC(K1)
           QBC2 = UNQIC(K2)
           QBC3 = UNQIC(K3)

           UNQMIN1 = AMIN1(QB1,QBC1)
           UNQMIN2 = AMIN1(QB2,QBC2)
           UNQMIN3 = AMIN1(QB3,QBC3)

          IF(HUN(K1).LT.HUNMIN) THEN
              QBC1 = UNQMIN1
          ENDIF
          IF(HUN(K2).LT.HUNMIN) THEN
              QBC2 = UNQMIN2
          ENDIF
          IF(HUN(K3).LT.HUNMIN) THEN
              QBC3 = UNQMIN3
          ENDIF

          QBX1 = QB1*ALPHABX1
          QBX2 = QB2*ALPHABX2
          QBX3 = QB3*ALPHABX3

          QBY1 = QB1*ALPHABY1
          QBY2 = QB2*ALPHABY2
          QBY3 = QB3*ALPHABY3

!        CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
!        C      ! FBH 2017
!               IF(IDRY(K1).NE.0.OR.IDRY(K2).NE.0.OR.IDRY(K3).NE.0) THEN
!                  CALL DRYAREA(IDRY,K1,K2,K3,QB1,QB2,QB3)
!                  CALL DRYAREA(IDRY,K1,K2,K3,QBX1,QBX2,QBX3)
!                  CALL DRYAREA(IDRY,K1,K2,K3,QBY1,QBY2,QBY3)
!                  CALL DRYAREA(IDRY,K1,K2,K3,QBC1,QBC2,QBC3)
!                  IF(IDRY(K1).EQ.-3) THEN
!                     QB1 = 0.0
!                     QBC1 = 0.0
!                  ENDIF
!                  IF(IDRY(K2).EQ.-3) THEN
!                     QB2 = 0.0
!                     QBC2 = 0.0
!                  ENDIF
!                  IF(IDRY(K3).EQ.-3) THEN
!                     QB3 = 0.0
!                     QBC3 = 0.0
!                  ENDIF
!               ENDIF
!        CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC

          BUS = (BI1*QBX1 + BI2*QBX2 + BI3*QBX3)/6.
          AUS = (AI1*QBY1 + AI2*QBY2 + AI3*QBY3)/6.

          A3I = AIRE(I)/3.

          CU1 = A3I*(QB1-QBC1)/UNFORML(K1)
          CU2 = A3I*(QB2-QBC2)/UNFORML(K2)
          CU3 = A3I*(QB3-QBC3)/UNFORML(K3)

         ! FBH 2017
          UNFSB(K1) = UNFSB(K1) - AUS - BUS - CU1
          UNFSB(K2) = UNFSB(K2) - AUS - BUS - CU2
          UNFSB(K3) = UNFSB(K3) - AUS - BUS - CU3
!          IF(IDRY(K1).EQ.-3) THEN
!             UNFSB0 = UNFSB(K1)
!             UNFSB(K1) = UNFSB0
!          ELSE
!              UNFSB(K1) = UNFSB(K1) - AUS - BUS - CU1
!          ENDIF
!
!          IF(IDRY(K2).EQ.-3) THEN
!             UNFSB0 = UNFSB(K2)
!             UNFSB(K2) = UNFSB0
!          ELSE
!              UNFSB(K2) = UNFSB(K2) - AUS - BUS - CU2
!          ENDIF
!
!          IF(IDRY(K3).EQ.-3) THEN
!             UNFSB0 = UNFSB(K3)
!             UNFSB(K3) = UNFSB0
!          ELSE
!             UNFSB(K3) = UNFSB(K3) - AUS - BUS - CU3
!          ENDIF

  10    CONTINUE

        RETURN
        END SUBROUTINE UNDERCOVERTRANSPORTRK4
!---------------------------------------------------------


      END SUBROUTINE UNDERCOVERTRANSPORT_ICE2D
