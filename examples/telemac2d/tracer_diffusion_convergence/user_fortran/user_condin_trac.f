!> @brief USER INITIALISES THE PHYSICAL PARAMETERS TRAC
      SUBROUTINE USER_CONDIN_TRAC
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC2D
      USE TPXO
      USE OKADA
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IPOIN
!
      DOUBLE PRECISION EIKON, X1, X2
!
      INTRINSIC EXP
!
!-----------------------------------------------------------------------
!
      IF(NTRAC.GT.0) THEN
        DO IPOIN=1,NPOIN
!
          X1 = -0.001D0
          X2 =  0.001D0
          IF (X(IPOIN).GE.X1 .AND. X(IPOIN).LE.X2) THEN
            T%ADR(1)%P%R(IPOIN) = 0.D0
          ELSE
            T%ADR(1)%P%R(IPOIN) = 1.D0
          ENDIF
!
        ENDDO
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
