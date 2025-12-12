!> @brief USER PRESCRIBES THE FREE SURFACE ELEVATION FOR LEVEL IMPOSED
!!        LIQUID BOUNDARIES.
!!
!! @param[in]     I  NUMBER OF LIQUID BOUNDARY
!! @param[in]     N  GLOBAL NUMBER OF POINT
!!                   IN PARALLEL NUMBER IN THE ORIGINAL MESH
!! @param[in,out] SL FREE SURFACE ELEVATION
      SUBROUTINE USER_SL
     &(I , N, SL)
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC2D
      USE INTERFACE_TELEMAC2D, EX_USER_SL => USER_SL, EX_SL => SL
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: I,N
      DOUBLE PRECISION, INTENT(INOUT) :: SL
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION T0, WH, WD, K, C
!
!-----------------------------------------------------------------------
!
      T0 = 10.D0
      WD = 0.32D0
      WH = WD*0.045D0
!
      K = SQRT(0.75D0*WH/WD**3)
      C = SQRT(GRAV*(WD+WH))
      SL = WD+WH/COSH(K*(C*AT-T0))**2
!
!-----------------------------------------------------------------------
!
      RETURN
      END
