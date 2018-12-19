!                ****************************
                 SUBROUTINE UNDERCOVER_SOLVE
!                ***************************
     &    (NPOIN,UNVP,UNFS,UNQP,UNTM,CLMP,NELEM,NODE1,NODE2,NODE3,
     &     A1,A2,A3,B1,B2,B3,UNUXP,UNUYP,
     &     UNQIC,HUN,HUNMIN,UNFORML,AIRE,W1,W2,W3,W4,W5)
!
!***********************************************************************
! TELEMAC2D   V8P0                                   19/12/2018
!***********************************************************************
!
!brief    SOLVES FINAL FEM SYSTEM UNDERCOVER TRANSPORT EQUATION
!          ORIGINAL NAME OF SUBROUTINE : UNDERCOVERTRANSPORT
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
!
       USE BIEF
       USE INTERFACE_KHIONE, EX_UNDERCOVER_SOLVE => UNDERCOVER_SOLVE
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPOIN,NELEM,NODE1(NELEM),NODE2(NELEM)
      INTEGER, INTENT(IN) :: NODE3(NELEM)
      DOUBLE PRECISION,INTENT(IN) :: UNVP(NPOIN),UNQP(NPOIN)
      DOUBLE PRECISION,INTENT(IN) :: CLMP(NPOIN),UNTM,A1(NELEM)
      DOUBLE PRECISION,INTENT(IN) :: A2(NELEM),A3(NELEM)
      DOUBLE PRECISION,INTENT(IN) :: B1(NELEM),B2(NELEM),B3(NELEM)
      DOUBLE PRECISION,INTENT(IN) :: UNFORML(NPOIN),HUN(NPOIN)
      DOUBLE PRECISION,INTENT(IN) :: UNQIC(NPOIN),HUNMIN,AIRE(NELEM)
      DOUBLE PRECISION,INTENT(INOUT) :: UNFS(NPOIN)
      DOUBLE PRECISION,INTENT(INOUT) :: UNUXP(NPOIN),UNUYP(NPOIN)
      TYPE(BIEF_OBJ)  , INTENT(INOUT) :: W1,W2,W3,W4,W5

!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I 
      DOUBLE PRECISION :: UNSUM_RK
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!

        DO I = 1,NPOIN
          W5%R(I) = 0.0
          IF(UNVP(I).GT.0.0) THEN
            ! BEDLOAD VELOCITY
              UNFS(I) = UNQP(I)/UNVP(I)
              ! TRANSPORT RATE/FRAZIL VELOCITY
          ELSE
              UNFS(I) = 0.0
          ENDIF

        ENDDO

        CALL UNDERCOVER_RK4
     &    (NPOIN,NELEM,NODE1,NODE2,NODE3,A1,A2,A3,B1,B2,B3,UNUXP,UNUYP,
     &     UNQP,UNQIC,HUN,HUNMIN,UNFORML,W5%R,AIRE)

        DO 31 I = 1,NPOIN
          W1%R(I) = W5%R(I)*CLMP(I)*UNTM
!          WRITE(*,'(I6,10F12.6)') I,W1%R(I),W5%R(I),UNQP(I),UNFS(I),
!     &                            UNVP(I)
          W5%R(I) = 0.0
!          UNFS0(I) = UNFS(I) + 0.5*W1%R_BED(I)
  31    CONTINUE

        CALL UNDERCOVER_RK4
     &   (NPOIN,NELEM,NODE1,NODE2,NODE3,A1,A2,A3,B1,B2,B3,UNUXP,UNUYP,
     &    UNQP,UNQIC,HUN,HUNMIN,UNFORML,W5%R,AIRE)

        DO 32 I = 1,NPOIN
          W2%R(I) = W5%R(I)*CLMP(I)*UNTM
          W5%R(I) = 0.0
!          UNFS0(I) = UNFS(I) + 0.5*W2%R_BED(I)
  32    CONTINUE

        CALL UNDERCOVER_RK4
     &    (NPOIN,NELEM,NODE1,NODE2,NODE3,A1,A2,A3,B1,B2,B3,UNUXP,UNUYP,
     &     UNQP,UNQIC,HUN,HUNMIN,UNFORML,W5%R,AIRE)

        DO 33 I = 1,NPOIN
          W3%R(I) = W5%R(I)*CLMP(I)*UNTM
          W5%R(I) = 0.0
!          UNFS0(I) = UNFS(I) + W3%R_BED(I)
  33    CONTINUE

        CALL UNDERCOVER_RK4
     &    (NPOIN,NELEM,NODE1,NODE2,NODE3,A1,A2,A3,B1,B2,B3,UNUXP,UNUYP,
     &     UNQP,UNQIC,HUN,HUNMIN,UNFORML,W5%R,AIRE)

        DO 34 I = 1,NPOIN
            W4%R(I) = W5%R(I)*CLMP(I)*UNTM
            W5%R(I) = 0.0
            UNSUM_RK = W1%R(I)+2*W2%R(I)+2*W3%R(I)
     &                 +W4%R(I)
            UNFS(I) = UNFS(I) + UNSUM_RK/6.0
  34    CONTINUE

        RETURN
      END SUBROUTINE UNDERCOVER_SOLVE
!---------------------------------------------------------
