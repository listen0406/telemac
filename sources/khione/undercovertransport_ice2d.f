!                ************************************
                 SUBROUTINE UNDERCOVERTRANSPORT_ICE2D
!                ************************************
!
     &(NPOIN,UNFS,UNVP,UNQP,CV,THETA1,THETA0,VBB,BETA1,ANFEM,
     & XFEM,YFEM,U,V,H,UNFORML,TIOUT,TIWX,TIWY,UNUXP,UNUYP,CNIEND,CHESTR
     & ,UNPSIZE,VBUN,HICE,TW,AT,AIRE,IF_UNTRAN,UNQIC,CLMP,NELEM,
     & NODE1,NODE2,NODE3,A1,A2,A3,B1,B2,B3,HUN,UNQBC,IUQBC,NUQSEC,KUNPD,
     & NUNQP,UNDTM,ADPL,UNTHETAC,MAXFRO,W1,W2,W3,W4,W5)
!
!***********************************************************************
! TELEMAC2D   V8P0                                   19/12/2018
!***********************************************************************
!
!brief    UNDERCOVER TRANSPORT OF ICE PARTICLE DYNAMICS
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
      USE DECLARATIONS_KHIONE, ONLY:EF,IUNDT,IUND,TINUN
      USE INTERFACE_KHIONE, EX_UNDERCOVER => UNDERCOVERTRANSPORT_ICE2D
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPOIN,NELEM,NODE1(NELEM),NODE2(NELEM)
      INTEGER, INTENT(IN) :: NODE3(NELEM),NUNQP(MAXFRO),KUNPD(MAXFRO)
      INTEGER, INTENT(IN) :: NUQSEC,IUQBC,MAXFRO
      INTEGER, INTENT(INOUT) :: IF_UNTRAN(NPOIN)
      DOUBLE PRECISION, INTENT(IN) :: A1(NELEM),A2(NELEM),A3(NELEM)
      DOUBLE PRECISION, INTENT(IN) :: B1(NELEM),B2(NELEM),B3(NELEM)
      DOUBLE PRECISION, INTENT(IN) :: CLMP(NPOIN),VBUN,UNPSIZE,TW(NPOIN)
      DOUBLE PRECISION, INTENT(IN) :: TIWY(NPOIN),U(NPOIN),V(NPOIN)
      DOUBLE PRECISION, INTENT(IN):: HICE(NPOIN),XFEM(NPOIN),YFEM(NPOIN)
      DOUBLE PRECISION, INTENT(IN) :: ANFEM(NPOIN),AT,CV(NPOIN)
      DOUBLE PRECISION, INTENT(IN) :: H(NPOIN),AIRE(NELEM)
      DOUBLE PRECISION, INTENT(IN) :: CNIEND(NPOIN),CHESTR(NPOIN)
      DOUBLE PRECISION, INTENT(IN) :: ADPL,UNTHETAC,TIWX(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: TIOUT(NPOIN),THETA1(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: THETA0(NPOIN),UNQIC(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: UNUXP(NPOIN),UNUYP(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: VBB(NPOIN),BETA1(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: UNDTM(MAXFRO),UNVP(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: UNFORML(NPOIN),UNFS(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: HUN(NPOIN),UNQP(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: UNQBC(MAXFRO,MAXFRO)
      TYPE(BIEF_OBJ)  , INTENT(INOUT) :: W1,W2,W3,W4,W5
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,NT,NTT
      DOUBLE PRECISION HUNMIN,UNS,UNTM,DEP,ERO,CVMIN,UNDQ,AVG_UNQIC
      DOUBLE PRECISION AVG_UNQP,CV1,HUF0,DETHF,HUF1,UNQI(NPOIN)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      HUNMIN = 1.0E-4
      UNS = 1.D0 - EF
!     EF : POROSITY OF SURFACE ICE
      CVMIN = 1.0D-5
      UNTM = TINUN/FLOAT(IUND)
      NT = IUND
!     
!     LOOP OVER NUMBER OF ITERATION OF UNDERCOVER TRANSPORT
! 
      DO NTT = 1,NT
!
!       1- COMPUTE UNDERCOVER ICE TRANSPORT CAPACITY
!
        CALL UNCAPACITY
     &      (VBUN,UNPSIZE,THETA1,THETA0,VBB,BETA1,IF_UNTRAN,UNQIC,
     &       UNQP,UNVP,UNFORML,TW,U,V,H,XFEM,YFEM,TIOUT,TIWX,TIWY,
     &       UNUXP,UNUYP,HICE,NPOIN,UNTM,CNIEND,CHESTR,UNTHETAC,ADPL)
!
!       2- BOUNDARY CONDITIONS FOR UNDERCOVER TRANSPORT       
!
        CALL UNIFBC(NPOIN,IUQBC,NUQSEC,KUNPD,NUNQP,UNQBC,UNQP,UNFS,
     &              UNQIC,UNVP,UNDTM,IUNDT,MAXFRO,AT)
!
!       3-RESOLUTION OF UNDERCOVER TRANSPORT USING FE + RK4
!
        CALL UNDERCOVER_SOLVE
     &      (NPOIN,UNVP,UNFS,UNQP,UNTM,CLMP,NELEM,NODE1,NODE2,NODE3,
     &       A1,A2,A3,B1,B2,B3,UNUXP,UNUYP,UNQIC,HUN,HUNMIN,UNFORML,
     &       AIRE,W1,W2,W3,W4,W5)
!
!       4- TRANPORT RATE CALCULATION
!      
        DO I = 1,NPOIN
          UNQI(I) = UNFS(I)*UNVP(I)     ! UNFS = Q/UF
          UNQP(I) = UNQI(I)   ! TRANSPORT RATE CACULATION
          IF(UNQP(I).LT.0)UNQP(I) = 0.D0
        ENDDO
!       
!       5- BOUNDARY CONDITIONS
!
        CALL UNIFBC(NPOIN,IUQBC,NUQSEC,KUNPD,NUNQP,UNQBC,UNQP,UNFS,
     &                    UNQIC,UNVP,UNDTM,IUNDT,MAXFRO,AT)
!
           DO  I = 1,NPOIN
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

            ENDDO
          ENDDO
      RETURN

!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      CONTAINS
!
!-----------------------------------------------------------------------
!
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
