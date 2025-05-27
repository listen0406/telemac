!                   **********************************
                    DOUBLE PRECISION FUNCTION TR3_NODE
!                   **********************************
!
     &( TIME , K, ITRAC, ENTET )
!
!***********************************************************************
! TELEMAC3D
!***********************************************************************
!
!brief    PRESCRIBES THE TRACER  FOR TRACER IMPOSED
!+                LIQUID BOUNDARIES.
!
!history  M.S.TURNBULL (HRW)
!+        29/04/2025 *** update later
!+        V9P1
!+   Node by node boundary is implemented, based on TR3
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| TIME           |-->| TIME OF TIME STEP
!| K              |-->| BOUNDARY NUMBER OF POINT
!| ITRAC          |-->| TRACER NUMBER
!| ENTET          |-->| LOGICAL, IF YES INFORMATION IS PRINTED
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC3D
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)          :: K,ITRAC
      DOUBLE PRECISION, INTENT(IN) :: TIME
      LOGICAL, INTENT(IN)          :: ENTET
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER N
      CHARACTER(LEN=12) :: FCT
      INTEGER IRANK
!
!-----------------------------------------------------------------------
!
!     RANK OF VALUE IN ARRAY TRACER OR IN LIQUID BOUNDARY FILE
!
      IF(OKTR3(K,ITRAC).AND.T3D_FILES(T3DIMP)%NAME(1:1).NE.' ') THEN
!
!       FCT WILL BE TR(N,ITRAC)
        N = MESH2D%NBOR%I(K)
        IF(NCSIZE.GT.1) N = MESH2D%KNOLG%I(N)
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
          WRITE(LU,*) 'TR3_NODE NOT PROGRAMMED FOR BOUNDARY ' //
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
          WRITE(LU,*) 'TR3_NODE NOT PROGRAMMED FOR MORE THAN 99 TRACERS'
          CALL PLANTE(1)
          STOP
        ENDIF
        CALL READ_FIC_FRLIQ(TR3_NODE,FCT,TIME,T3D_FILES(T3DIMP)%LU,
     &                      ENTET,OKTR3(K,ITRAC))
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
