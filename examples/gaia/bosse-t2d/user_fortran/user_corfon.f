!> @brief MODIFIES THE BOTTOM TOPOGRAPHY.
      SUBROUTINE USER_CORFON
!
      USE BIEF
      USE DECLARATIONS_TELEMAC2D
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
      DOUBLE PRECISION PI
      INTEGER I
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      !  Bosse à t=0
      !
      PI=3.141592653D0
      DO I=1,NPOIN
        ZF%R(I) = 0.D0
        IF (X(I).GE.2.D0.AND.X(I).LE.10.D0) THEN
          ZF%R(I)=0.1D0*SIN(PI*(X(I)-2.D0)/8.D0)**2
        ENDIF
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
