!                ************************************
                        SUBROUTINE UNIFBC
!                ************************************
!
     & (NPOIN,IUQBC,NUQSEC,KUNPD,NUNQP,UNQBC,UNQP,UNFS,
     &  UNQIC,UNVP,UNDTM,IUNDT,MAXFRO,AT)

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
      USE INTERFACE_KHIONE, EX_UNIFBC=> UNIFBC
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
        INTEGER, INTENT(INOUT) :: IUNDT
        INTEGER, INTENT(IN)    :: MAXFRO,IUQBC,NUQSEC,NPOIN
        INTEGER, INTENT(IN)    :: NUNQP(MAXFRO),KUNPD(MAXFRO)
        DOUBLE PRECISION,INTENT(IN) :: UNQIC(NPOIN),UNQBC(MAXFRO,MAXFRO)
        DOUBLE PRECISION,INTENT(IN) :: UNDTM(MAXFRO),UNVP(NPOIN),AT
        DOUBLE PRECISION,INTENT(INOUT) :: UNQP(NPOIN),UNFS(NPOIN)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
        INTEGER :: I,J,K,NBC
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
         K = 0
         DO I = 1,NUQSEC
!               NUQSEC : NUMBER OF UNDERCOVER BOUNDARY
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
