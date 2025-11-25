!> @brief PRESCRIBES THE U VELOCITY FOR VEL IMPOSED LIQUID BOUNDARIES.
!!
!! @param[in]     K BOUNDARY NUMBER OF POINT
      DOUBLE PRECISION FUNCTION U_NODE
     &( K )
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC2D
      USE INTERFACE_TELEMAC2D, EX_U_NODE => U_NODE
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
!     IF THE LIQUID BOUNDARY FILE EXISTS, ATTEMPTS TO FIND
!     THE VALUE IN IT. IF YES, OKVIT REMAINS TO .TRUE. FOR NEXT CALLS
!                      IF  NO, OKVIT SET     TO .FALSE.
!
      IF(OK_U(K).AND.T2D_FILES(T2DIMP)%NAME(1:1).NE.' ') THEN
!
!       FCT WILL BE U(1), U(2), ETC, DEPENDING ON N
        N = MESH%NBOR%I(K)
        IF(NCSIZE.GT.1) N = MESH%KNOLG%I(N)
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
          WRITE(LU,*) 'U_NODE NOT PROGRAMMED FOR BOUNDARY ' //
     &                'NODE NUMBER GREATER THAN 9999999'
          CALL PLANTE(1)
          STOP
        ENDIF
        CALL READ_FIC_FRLIQ(U_NODE,FCT,AT,T2D_FILES(T2DIMP)%LU,
     &                      ENTET,OK_U(K))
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
