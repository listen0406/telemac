!> @brief    USER PRESCRIBES THE FREE SURFACE ELEVATION GRADIENT
!+                IMPOSED LIQUID BOUNDARIES.
!!@param[in] ENTET       IF YES, LISTING PRINTOUTS ALLOWED
!!@param[in] I           NUMBER OF LIQUID BOUNDARY
!!@param[in] N           GLOBAL NUMBER OF POINT IN PARALLEL NUMBER OF POINT IN ORIGINAL MESH
!!@param[in,out] DEDX3   THE FREE SURFACE ELEVATION GRADIENT
!!@param[in] TIME        TIME OF TIME STEP


       SUBROUTINE USER_DEDX3
     &(I, TIME, N, ENTET, DEDX3)
!     
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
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
      DOUBLE PRECISION , INTENT(INOUT) :: DEDX3
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!-----------------------------------------------------------------------
!
!
!-----------------------------------------------------------------------
!
      RETURN
      END
