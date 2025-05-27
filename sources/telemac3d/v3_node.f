!                   *********************************
                    DOUBLE PRECISION FUNCTION V3_NODE
!                   *********************************
!
     &( TIME , K , ENTET )
!
!***********************************************************************
! TELEMAC3D
!***********************************************************************
!
!brief    PRESCRIBES THE VELOCITY FOR VEL IMPOSED
!+                LIQUID BOUNDARIES.
!
!history  M.S.TURNBULL (HRW)
!+        07/04/2025 *** update later
!+        V9P1
!+   Node by node boundary is implemented, based on VIT3
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| ENTET          |-->| LOGICAL, IF YES INFORMATION IS PRINTED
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
!     THE VALUE IN IT. IF YES, OK REMAINS TO .TRUE. FOR NEXT CALLS
!                      IF  NO, OK IS SET  TO .FALSE.
!
      IF(OKV3(K).AND.T3D_FILES(T3DIMP)%NAME(1:1).NE.' ') THEN
        N = MESH2D%NBOR%I(K)
        IF(NCSIZE.GT.1) N = MESH2D%KNOLG%I(N)
        FCT='V(          '
        IF(N.LT.10) THEN
          WRITE(FCT(3:3),FMT='(I1)') N
          FCT(4:4)=')'
        ELSEIF(N.LT.100) THEN
          WRITE(FCT(3:4),FMT='(I2)') N
          FCT(5:5)=')'
        ELSEIF(N.LT.1000) THEN
          WRITE(FCT(3:5),FMT='(I3)') N
          FCT(6:6)=')'
        ELSEIF(N.LT.10000) THEN
          WRITE(FCT(3:6),FMT='(I4)') N
          FCT(7:7)=')'
        ELSEIF(N.LT.100000) THEN
          WRITE(FCT(3:7),FMT='(I5)') N
          FCT(8:8)=')'
        ELSE
          WRITE(LU,*) 'V3_NODE NOT PROGRAMMED FOR BOUNDARY ' //
     &                'NODE NUMBER GREATER THAN 99999'
          CALL PLANTE(1)
          STOP
        ENDIF
        CALL READ_FIC_FRLIQ(V3_NODE,FCT,TIME,T3D_FILES(T3DIMP)%LU,
     &                      ENTET,OKV3(K))
!
      ELSE
        WRITE(LU,*) 'PROBLEM WITH V IN NODE BY NODE ' //
     &              'LIQUID BOUNDARY FILE'
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
