!                   **********************************
                    DOUBLE PRECISION FUNCTION SL3_NODE
!                   **********************************
!
     &( TIME , K , ENTET )
!
!***********************************************************************
! TELEMAC3D
!***********************************************************************
!
!brief    PRESCRIBES THE FREE SURFACE ELEVATION FOR LEVEL
!+                IMPOSED LIQUID BOUNDARIES.
!
!history  M.S.TURNBULL (HRW)
!+        07/04/2025 *** update later
!+        V9P1
!+   Node by node boundary is implemented, based on SL3
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| ENTET          |-->| IF YES, LISTING PRINTOUTS ALLOWED
!| K              |-->| BOUNDARY NUMBER OF POINT
!| TIME           |-->| TIME OF TIME STEP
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
      INTEGER          , INTENT(IN) :: K
      DOUBLE PRECISION , INTENT(IN) :: TIME
      LOGICAL          , INTENT(IN) :: ENTET
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER N
      CHARACTER(LEN=12) :: FCT
!
!-----------------------------------------------------------------------
!
!     IF LIQUID BOUNDARY FILE EXISTS, ATTEMPTS TO FIND
!     THE VALUE IN IT. IF YES, OKSL3 REMAINS TO .TRUE. FOR NEXT CALLS
!                      IF  NO, OKSL3 IS SET  TO .FALSE.
!
      IF(OKSL3(K).AND.T3D_FILES(T3DIMP)%NAME(1:1).NE.' ') THEN
        N = MESH2D%NBOR%I(K)
        IF(NCSIZE.GT.1) N = MESH2D%KNOLG%I(N)
        FCT='SL(         '
        IF(N.LT.10) THEN
          WRITE(FCT(4:4),FMT='(I1)') N
          FCT(5:5)=')'
        ELSEIF(N.LT.100) THEN
          WRITE(FCT(4:5),FMT='(I2)') N
          FCT(6:6)=')'
        ELSEIF(N.LT.1000) THEN
          WRITE(FCT(4:6),FMT='(I3)') N
          FCT(7:7)=')'
        ELSEIF(N.LT.10000) THEN
          WRITE(FCT(4:7),FMT='(I4)') N
          FCT(8:8)=')'
        ELSEIF(N.LT.100000) THEN
          WRITE(FCT(4:8),FMT='(I5)') N
          FCT(9:9)=')'
        ELSE
          WRITE(LU,*) 'SL3_NODE NOT PROGRAMMED FOR BOUNDARY ' //
     &                'NODE NUMBER GREATER THAN 99999'
          CALL PLANTE(1)
          STOP
        ENDIF
        CALL READ_FIC_FRLIQ(SL3_NODE,FCT,TIME,T3D_FILES(T3DIMP)%LU,
     &                      ENTET,OKSL3(K))
!
      ELSE
        WRITE(LU,*) 'PROBLEM WITH ELEVATION IN NODE BY NODE ' //
     &              'LIQUID BOUNDARY FILE'
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
