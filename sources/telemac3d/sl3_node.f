!> @brief PRESCRIBES THE FREE SURFACE ELEVATION FOR LEVEL
!!        IMPOSED LIQUID BOUNDARIES.
!!
!! @param[in]     ENTET IF YES, LISTING PRINTOUTS ALLOWED
!! @param[in]     K     BOUNDARY NUMBER OF POINT
!! @param[in]     TIME  TIME OF TIME STEP
      DOUBLE PRECISION FUNCTION SL3_NODE
     &( TIME , K , ENTET )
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
      CHARACTER(LEN=14) FCT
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
        ELSEIF(N.LT.1000000) THEN
          WRITE(FCT(4:9),FMT='(I6)') N
          FCT(10:10)=')'
        ELSEIF(N.LT.10000000) THEN
          WRITE(FCT(4:10),FMT='(I7)') N
          FCT(11:11)=')'
        ELSE
          WRITE(LU,*) 'SL3_NODE NOT PROGRAMMED FOR BOUNDARY ' //
     &                'NODE NUMBER GREATER THAN 9999999'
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
