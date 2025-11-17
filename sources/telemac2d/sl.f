!> @brief PRESCRIBES THE FREE SURFACE ELEVATION FOR LEVEL IMPOSED
!!        LIQUID BOUNDARIES.
!!
!! @param[in]     I NUMBER OF LIQUID BOUNDARY
!! @param[in]     N GLOBAL NUMBER OF POINT
!!                  IN PARALLEL NUMBER IN THE ORIGINAL MESH
      DOUBLE PRECISION FUNCTION SL
     &( I , N )
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC2D
      USE INTERFACE_TELEMAC2D, EX_SL => SL
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: I,N
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=12) FCT
!
!-----------------------------------------------------------------------
!
!     IF THE LIQUID BOUNDARY FILE EXISTS, ATTEMPTS TO FIND
!     THE VALUE IN IT. IF YES, OKSL REMAINS TO .TRUE. FOR NEXT CALLS
!                      IF  NO, OKSL IS SET  TO .FALSE.
!
      IF(OKSL(I).AND.T2D_FILES(T2DIMP)%NAME(1:1).NE.' ') THEN
!
!       FCT WILL BE SL(1), SL(2), ETC, SL(9999), DEPENDING ON I
        FCT='SL(         '
        IF(I.LT.10) THEN
          WRITE(FCT(4:4),FMT='(I1)') I
          FCT(5:5)=')'
        ELSEIF(I.LT.100) THEN
          WRITE(FCT(4:5),FMT='(I2)') I
          FCT(6:6)=')'
        ELSEIF(I.LT.1000) THEN
          WRITE(FCT(4:6),FMT='(I3)') I
          FCT(7:7)=')'
        ELSEIF(I.LT.10000) THEN
          WRITE(FCT(4:7),FMT='(I4)') I
          FCT(8:8)=')'
        ELSE
          WRITE(LU,*) 'SL NOT PROGRAMMED FOR MORE THAN 9999 BOUNDARIES'
          CALL PLANTE(1)
          STOP
        ENDIF
        CALL READ_FIC_FRLIQ(SL,FCT,AT,T2D_FILES(T2DIMP)%LU,
     &                      ENTET,OKSL(I))
!
      ENDIF
!
      IF(.NOT.OKSL(I).OR.T2D_FILES(T2DIMP)%NAME(1:1).EQ.' ') THEN
!
!     SL IS READ FROM THE STEERING FILE, BUT MAY BE CHANGED
!
        IF(NCOTE.GE.I) THEN
          SL = COTE(I)
          ! USER UDPATE OF VALUE
          CALL USER_SL(I, N, SL)
        ELSE
          WRITE(LU,101) I
101       FORMAT(1X,/,1X,'SL: MORE PRESCRIBED ELEVATIONS ARE REQUIRED'
     &             ,/,1X,'     IN THE PARAMETER FILE'
     &             ,/,1X,'     AT LEAST ',1I6,' MUST BE GIVEN')
          CALL PLANTE(1)
          STOP
        ENDIF
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
