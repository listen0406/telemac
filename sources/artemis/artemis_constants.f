!> @brief Sets a number of constants used by ARTEMIS, like PI, etc.
      SUBROUTINE ARTEMIS_CONSTANTS
!
      USE DECLARATIONS_ARTEMIS
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTRINSIC ATAN
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     VARIOUS CONSTANTS LINKED TO PI
!
!     for ALGORITHMIC DIFFERENTIATION using the formula below
      PI = 4.D0 * ATAN( 1.D0 )
      DEUPI  = 2.D0*PI
      PISUR2 = PI/2.D0
      USDPI  = 1.D0/DEUPI
      RADDEG = 180.D0/PI
      DEGRAD = PI/180.D0
!
!-----------------------------------------------------------------------
!
      RETURN
      END
