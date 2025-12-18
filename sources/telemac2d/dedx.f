!> @brief    PRESCRIBES THE FREE SURFACE GRADIENT FOR LEVEL IMPOSED
!!                LIQUID BOUNDARIES.
!!@param[in] I  NUMBER OF LIQUID BOUNDARIES
!!@param[in] N  GLOBAL NUMBER OF POINTS IN PARALLEL NUMBER IN THE ORIGINAL MESH

      DOUBLE PRECISION FUNCTION DEDX
     &( I , N )

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC2D
      USE INTERFACE_TELEMAC2D, EX_DEDX => DEDX
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: I,N
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=9) FCT
!
!-----------------------------------------------------------------------
!
!     IF THE LIQUID BOUNDARY FILE EXISTS, ATTEMPTS TO FIND
!     THE VALUE IN IT. IF YES, OKSL REMAINS TO .TRUE. FOR NEXT CALLS
!                      IF  NO, OKSL IS SET  TO .FALSE.
!
      IF(OKDEDX(I).AND.T2D_FILES(T2DIMP)%NAME(1:1).NE.' ') THEN
!
!       FCT WILL BE SL(1), SL(2), ETC, SL(99), DEPENDING ON I
        FCT='DEDX(    '
        IF(I.LT.10) THEN
          WRITE(FCT(6:6),FMT='(I1)') I
          FCT(7:7)=')'
        ELSEIF(I.LT.100) THEN
          WRITE(FCT(6:7),FMT='(I2)') I
          FCT(8:8)=')'
        ELSE
          WRITE(LU,*) 'DEDX NOT PROGRAMMED FOR MORE THAN 99 BOUNDARIES'
          CALL PLANTE(1)
          STOP
        ENDIF
        CALL READ_FIC_FRLIQ(DEDX,FCT,AT,T2D_FILES(T2DIMP)%LU,
     &                      ENTET,OKDEDX(I))
!
      ENDIF
!
      IF(.NOT.OKDEDX(I).OR.T2D_FILES(T2DIMP)%NAME(1:1).EQ.' ') THEN
!
!     PROGRAMMABLE PART
!     SL IS READ FROM THE STEERING FILE, BUT MAY BE CHANGED
!
        IF(NGRAD_COTE.GE.I) THEN
          DEDX = GRAD_COTE(I)
        ELSE
          WRITE(LU,101) I
101       FORMAT(1X,/,1X,'DEDX: MORE WATER LEVEL GRADIENTS ARE REQUIRED'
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
