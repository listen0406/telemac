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
      INTEGER I,ITRAC
!
!-----------------------------------------------------------------------
!
      IF(NTRAC.GT.0) THEN
        ITRAC = 1
        DO I=1,NPOIN
          IF(X(I).LE.250.D0) THEN
            T%ADR(ITRAC)%P%R(I) = 100.D0
          ENDIF
        ENDDO
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
