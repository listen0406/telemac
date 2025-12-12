!> @brief MODIFIES THE BOTTOM TOPOGRAPHY.
      SUBROUTINE USER_CORFON
!
      USE BIEF
      USE DECLARATIONS_TELEMAC2D
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
      DOUBLE PRECISION H00, R, A, L
!
!-----------------------------------------------------------------------
!
      H00 = 0.1D0
      A  = 1.0D0
      L  = 4.0D0

      DO I=1,NPOIN
        R = SQRT((X(I)-L/2.D0)**2 + (Y(I)-L/2.D0)**2)
        ZF%R(I) = -H00*(1.D0 - R**2/A**2)
      ENDDO
      RETURN
      END
