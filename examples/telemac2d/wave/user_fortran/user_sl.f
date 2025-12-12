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
      DOUBLE PRECISION A,WPLG,PER, PI
!
!-----------------------------------------------------------------------
!
      PI = 4.D0*ATAN(1.D0)
      PER = 0.5D0
      WPLG = 2.D0*PI/PER
      A = 0.05D0
      SL = 10.D0 + A*SIN(WPLG*AT)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
