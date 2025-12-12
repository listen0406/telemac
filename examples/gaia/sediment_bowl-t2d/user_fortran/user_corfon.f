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
      DOUBLE PRECISION H00,R,A,L,SC
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      H00 = 0.1D0
      A  = 1.D0
      L  = 4.D0
      SC = 1.D0

      DO I=1,NPOIN
        R = SQRT((X(I)-L/2.D0)**2 + (Y(I)-L/2.D0)**2)
        ZF%R(I) = -H00*(1.D0 - R**2/SC*A**2)
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
