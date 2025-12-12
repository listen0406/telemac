!> @brief USER INITIALISES DEPTH
      SUBROUTINE USER_CONDI3D_H
!
      USE BIEF
      USE INTERFACE_TELEMAC3D, EX_USER_CONDI3D_H => USER_CONDI3D_H
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC3D
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!-----------------------------------------------------------------------
!
      INTEGER I
!
!-----------------------------------------------------------------------
!
      DO I=1,NPOIN2
        IF(X(I).LT.250.D0) THEN
          H%R(I) = 4.D0
        ELSE
          H%R(I) = 2.D0
        ENDIF
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
