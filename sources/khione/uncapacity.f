!             *********************
              SUBROUTINE UNCAPACITY
!             *********************
     &  (VBUN,UNPSIZE,THETA1,THETA0,VBB,BETA1,IF_UNTRAN,UNQIC,
     &   UNQP,UNVP,UNFORML,TW,U,V,H,XFEM,YFEM,TIOUT,TIWX,TIWY,
     &   UNUXP,UNUYP,HICE,NPOIN,UNTM,CNIEND,CHESTR,UNTHETAC,ADPL)
!***********************************************************************
! TELEMAC2D   V8P0                                   19/12/2018
!***********************************************************************
!
!brief    ESTIMATES UNDERCOVER ICE TRANSPORT CAPACITY
!
!history  FENGBIN.(UK) S. BOURBAN & R. ATA
!+        24/12/2018
!+        V8P0
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| AT             |-->|
!| WINDX,WINDY    |-->|
!| PLUIE          |-->|
!| MESH           |-->|
!| MAXFRO         |-->|
!| MARDAT,MARTIM  |-->|
!| NPOIN          |-->|
!| NELEM,NELMAX   |-->|
!| CHESTR         |-->|
!| U              |-->|
!| V              |-->|
!| H              |-->|
!| X,Y            |-->|
!| IND_T          |-->| INDEX OF TEMPERATURE IN TRACER TABLE
!| T              |-->| TABLE OF ALL TRACERS (TEMPERATURE,FRAZIL,ETC.)
!| T1,T2,T3       |<->| WORKING ARRAYS
!| ZF             |-->| BATHYMTRY
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      USE BIEF
      USE DECLARATIONS_KHIONE, ONLY:ROI,GRAVT,RHOW
      USE INTERFACE_KHIONE, EX_UNCAPACITY => UNCAPACITY
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER,          INTENT(IN) :: NPOIN
      INTEGER,        INTENT(INOUT)  :: IF_UNTRAN(NPOIN)
      DOUBLE PRECISION,INTENT(IN) :: VBUN,UNPSIZE,TW(NPOIN),ADPL
      DOUBLE PRECISION,INTENT(IN) :: TIWX(NPOIN),TIWY(NPOIN)
      DOUBLE PRECISION,INTENT(IN) :: HICE(NPOIN)
      DOUBLE PRECISION,INTENT(IN) :: CNIEND(NPOIN),CHESTR(NPOIN)
      DOUBLE PRECISION,INTENT(IN) :: XFEM(NPOIN),YFEM(NPOIN),U(NPOIN)
      DOUBLE PRECISION,INTENT(IN) :: V(NPOIN),H(NPOIN),UNTM,UNTHETAC
      DOUBLE PRECISION,INTENT(INOUT) :: THETA1(NPOIN),THETA0(NPOIN)
      DOUBLE PRECISION,INTENT(INOUT) :: VBB(NPOIN),BETA1(NPOIN)
      DOUBLE PRECISION,INTENT(INOUT) :: UNQIC(NPOIN),UNQP(NPOIN)
      DOUBLE PRECISION,INTENT(INOUT) :: UNUXP(NPOIN),UNUYP(NPOIN)
      DOUBLE PRECISION,INTENT(INOUT) :: TIOUT(NPOIN),UNFORML(NPOIN)
      DOUBLE PRECISION,INTENT(INOUT) :: UNVP(NPOIN)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
      DOUBLE PRECISION  VIS,VWXP,VWYP,WS2,WS1,X1,Y1,HHP,US,US2,
     &                      UNDSTAR,USC2,USP2,T,UNT,CNIC,S,R,
     &                      UNTHETA,UNCTHETAC,UNTHETAP,HMIN
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!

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

