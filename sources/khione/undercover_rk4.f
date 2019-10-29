!                ************************************
                      SUBROUTINE UNDERCOVER_RK4
!                ************************************
     & (NPOIN,NELEM,NODE1,NODE2,NODE3,A1,A2,A3,B1,B2,B3,UNUXP,UNUYP,
     &  UNQP,UNQIC,HUN,HUNMIN,UNFORML,UNFSB,AIRE)
!
!***********************************************************************
! TELEMAC2D   V8P0                                   19/12/2018
!***********************************************************************
!
!brief    SOLVES IN TIME UNDERCOVER TRANSPORT WITH RK4 METHOD
!          ORIGINAL NAME :UNDERCOVERTRANSPORTRK4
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
      USE INTERFACE_KHIONE, EX_UNDERCOVER_RK4 => UNDERCOVER_RK4
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
        INTEGER, INTENT(IN):: NELEM,NODE1(NELEM),NODE2(NELEM)
        INTEGER, INTENT(IN):: NODE3(NELEM),NPOIN
        DOUBLE PRECISION,INTENT(IN) :: A1(NELEM),A2(NELEM),A3(NELEM)
        DOUBLE PRECISION,INTENT(IN) :: B1(NELEM),B2(NELEM),B3(NELEM)
        DOUBLE PRECISION,INTENT(IN) :: HUN(NPOIN),UNFORML(NPOIN)
        DOUBLE PRECISION,INTENT(IN) :: UNUXP(NPOIN),UNUYP(NPOIN)
        DOUBLE PRECISION,INTENT(IN) :: AIRE(NELEM),HUNMIN
        DOUBLE PRECISION,INTENT(IN) :: UNQP(NPOIN),UNQIC(NPOIN)
        DOUBLE PRECISION,INTENT(INOUT) :: UNFSB(NPOIN)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
        INTEGER I,K1,K2,K3
        DOUBLE PRECISION :: AI1,AI2,AI3,BI1,BI2,BI3,ALPHABX1,ALPHABX2,
     &                      ALPHABX3,ALPHABY1,ALPHABY2,ALPHABY3,QB1,QB2,
     &                      QB3,QBC1,QBC2,QBC3,UNQMIN1,UNQMIN2,UNQMIN3,
     &                      QBX1,QBX2,QBX3,QBY1,QBY2,QBY3,BUS,AUS,A3I,
     &                      CU1,CU2,CU3,UNFSB0
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+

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
!
          A3I = AIRE(I)/3.
!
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
        END SUBROUTINE UNDERCOVER_RK4
!---------------------------------------------------------


