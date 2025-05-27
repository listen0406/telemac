!                   *********************************
                    DOUBLE PRECISION FUNCTION TR_NODE
!                   *********************************
!
     &( K , ITRAC)
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!brief    PRESCRIBES THE TRACER VALUES FOR TRACER IMPOSED
!+                LIQUID BOUNDARIES.
!
!history  M.S.TURNBULL (HRW)
!+        29/04/2025 *** update later
!+        V9P1
!+   Node by node boundary is implemented, based on TR
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| K              |-->| BOUNDARY NUMBER OF POINT
!| ITRAC          |-->| TRACER RANK
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC2D
      USE INTERFACE_TELEMAC2D, EX_TR_NODE => TR_NODE
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)    :: K,ITRAC
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER N
      CHARACTER(LEN=12) FCT
      INTEGER IRANK
!
!-----------------------------------------------------------------------
!
!     IF LIQUID BOUNDARY FILE EXISTS, ATTEMPTS TO FIND
!     THE VALUE IN IT. IF YES, OKTR REMAINS TO .TRUE. FOR NEXT CALLS
!                      IF  NO, OKTR SET     TO .FALSE.
!     RANK OF VALUE IN ARRAY TRACER OR IN LIQUID BOUNDARY FILE
!
      IF(OKTR(K,ITRAC).AND.T2D_FILES(T2DIMP)%NAME(1:1).NE.' ') THEN
!
!       FCT WILL BE TR(N,ITRAC)
        N = MESH%NBOR%I(K)
        IF(NCSIZE.GT.1) N = MESH%KNOLG%I(N)
        FCT='TR(         '
        IRANK=4
        IF(N.LT.10) THEN
          WRITE(FCT(IRANK:IRANK),FMT='(I1)') N
          IRANK=IRANK+1
          FCT(IRANK:IRANK)=','
        ELSEIF(N.LT.100) THEN
          WRITE(FCT(IRANK:IRANK+1),FMT='(I2)') N
          IRANK=IRANK+2
          FCT(IRANK:IRANK)=','
        ELSEIF(N.LT.1000) THEN
          WRITE(FCT(IRANK:IRANK+2),FMT='(I3)') N
          IRANK=IRANK+3
          FCT(IRANK:IRANK)=','
        ELSEIF(N.LT.10000) THEN
          WRITE(FCT(IRANK:IRANK+3),FMT='(I4)') N
          IRANK=IRANK+4
          FCT(IRANK:IRANK)=','
        ELSEIF(N.LT.100000) THEN
          WRITE(FCT(IRANK:IRANK+4),FMT='(I5)') N
          IRANK=IRANK+5
          FCT(IRANK:IRANK)=','
        ELSE
          WRITE(LU,*) 'TR_NODE NOT PROGRAMMED FOR BOUNDARY ' //
     &                'NODE NUMBER GREATER THAN 99999'
          CALL PLANTE(1)
          STOP
        ENDIF
        IRANK=IRANK+1
        IF(ITRAC.LT.10) THEN
          WRITE(FCT(IRANK:IRANK),FMT='(I1)') ITRAC
          IRANK=IRANK+1
          FCT(IRANK:IRANK)=')'
        ELSEIF(ITRAC.LT.100) THEN
          WRITE(FCT(IRANK:IRANK+1),FMT='(I2)') ITRAC
          IRANK=IRANK+2
          FCT(IRANK:IRANK)=')'
        ELSE ! Probably unused because ntrac<maxtrac
          WRITE(LU,*) 'TR_NODE NOT PROGRAMMED FOR MORE THAN 99 TRACERS'
          CALL PLANTE(1)
          STOP
        ENDIF
        CALL READ_FIC_FRLIQ(TR_NODE,FCT,AT,T2D_FILES(T2DIMP)%LU,
     &                      ENTET,OKTR(K,ITRAC))
!
      ELSE
        WRITE(LU,*) 'PROBLEM WITH TR IN NODE BY NODE ' //
     &              'LIQUID BOUNDARY FILE'
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
