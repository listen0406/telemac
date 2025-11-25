!> @brief PRESCRIBES THE VELOCITY FOR VEL IMPOSED
!!        LIQUID BOUNDARIES.
!!
!! @param[in]     ENTET LOGICAL, IF YES INFORMATION IS PRINTED
!! @param[in]     K     BOUNDARY NUMBER OF POINT
!! @param[in]     TIME  TIME OF TIME STEP
      DOUBLE PRECISION FUNCTION U3_NODE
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
!     THE VALUE IN IT. IF YES, OK REMAINS TO .TRUE. FOR NEXT CALLS
!                      IF  NO, OK IS SET  TO .FALSE.
!
      IF(OKU3(K).AND.T3D_FILES(T3DIMP)%NAME(1:1).NE.' ') THEN
        N = MESH2D%NBOR%I(K)
        IF(NCSIZE.GT.1) N = MESH2D%KNOLG%I(N)
        FCT='U(          '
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
        ELSEIF(N.LT.1000000) THEN
          WRITE(FCT(3:8),FMT='(I6)') N
          FCT(9:9)=')'
        ELSEIF(N.LT.10000000) THEN
          WRITE(FCT(3:9),FMT='(I7)') N
          FCT(10:10)=')'
        ELSE
          WRITE(LU,*) 'U3_NODE NOT PROGRAMMED FOR BOUNDARY ' //
     &                'NODE NUMBER GREATER THAN 9999999'
          CALL PLANTE(1)
          STOP
        ENDIF
        CALL READ_FIC_FRLIQ(U3_NODE,FCT,TIME,T3D_FILES(T3DIMP)%LU,
     &                      ENTET,OKU3(K))
!
      ELSE
        WRITE(LU,*) 'PROBLEM WITH U IN NODE BY NODE ' //
     &              'LIQUID BOUNDARY FILE'
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
