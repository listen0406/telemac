!> @brief PRESCRIBES THE FREE SURFACE ELEVATION FOR LEVEL IMPOSED
!!        LIQUID BOUNDARIES.
!!
!! @param[in]     K BOUNDARY NUMBER OF POINT
      DOUBLE PRECISION FUNCTION SL_NODE
     &( K )
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC2D
      USE INTERFACE_TELEMAC2D, EX_SL_NODE => SL_NODE
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: K
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER N
      CHARACTER(LEN=14) FCT
!
!-----------------------------------------------------------------------
!
!     IF THE LIQUID BOUNDARY FILE EXISTS, ATTEMPTS TO FIND
!     THE VALUE IN IT. IF YES, OKSL REMAINS TO .TRUE. FOR NEXT CALLS
!                      IF  NO, OKSL IS SET  TO .FALSE.
!
      IF(OKSL(K).AND.T2D_FILES(T2DIMP)%NAME(1:1).NE.' ') THEN
!
!       FCT WILL BE SL(1), SL(2), ETC, DEPENDING ON N
        N = MESH%NBOR%I(K)
        IF(NCSIZE.GT.1) N = MESH%KNOLG%I(N)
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
          WRITE(LU,*) 'SL_NODE NOT PROGRAMMED FOR BOUNDARY ' //
     &                'NODE NUMBER GREATER THAN 9999999'
          CALL PLANTE(1)
          STOP
        ENDIF
        CALL READ_FIC_FRLIQ(SL_NODE,FCT,AT,T2D_FILES(T2DIMP)%LU,
     &                      ENTET,OKSL(K))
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
