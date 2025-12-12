!> @brief USER INITIALISES THE PHYSICAL PARAMETERS H
      SUBROUTINE USER_CONDIN_H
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
      INTEGER I
      DOUBLE PRECISION WD
!
!-----------------------------------------------------------------------
!
      WD = 0.05D0
!
      DO I=1,NPOIN
        IF(X(I).GT.6.D0) THEN
          H%R(I) = 0.D0
        ELSE
          H%R(I) = X(I)/20.D0+WD/COS(ATAN(WD))
        ENDIF
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
