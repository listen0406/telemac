!> @brief USER PRESCRIBES THE FREE SURFACE ELEVATION FOR LEVEL
!!        IMPOSED LIQUID BOUNDARIES.
!!
!! @param[in]     I     NUMBER OF LIQUID BOUNDARY
!! @param[in]     TIME  TIME OF TIME STEP
!! @param[in]     N     GLOBAL NUMBER OF POINT
!!                      IN PARALLEL NUMBER OF POINT IN ORIGINAL MESH
!! @param[in]     ENTET IF YES, LISTING PRINTOUTS ALLOWED
!! @param[in,out] SL3   THE FREE SURFACE ELEVATION
      SUBROUTINE USER_SL3
     &(I, TIME, N, ENTET, SL3)
!
      USE DECLARATIONS_SPECIAL
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC3D
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER          , INTENT(IN) :: I,N
      DOUBLE PRECISION , INTENT(IN) :: TIME
      LOGICAL          , INTENT(IN) :: ENTET
      DOUBLE PRECISION , INTENT(INOUT) :: SL3
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION PI,OMEGA,A
!
!-----------------------------------------------------------------------
!
      PI = 4.D0*ATAN(1.D0)
      OMEGA = PI/300.D0
      A = 0.275D0
      SL3 = A*(COS(OMEGA*TIME)-1.D0)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
