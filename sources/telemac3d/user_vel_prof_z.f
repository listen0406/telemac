!> @brief GIVES THE VELOCITY VERTICAL PROFILE AT ENTRANCES.
!!        THIS PROFILE IS LOGARITHMIC AND DESIGNED SO THAT THE
!!        INTEGRAL ON THE VERTICAL EQUALS THE DEPTH.
!!
!! @param[in,out] VEL_PROF_Z
!! @param[in]     I          NUMBER OF THE LIQUID BOUNDARY
!! @param[in]     IPOIN2     2D GLOBAL NUMBER OF POINT CONSIDERED
!! @param[in]     IPLAN      PLAN NUMBER
!! @param[in]     IOPT       OPTION FOR VELOCITY PROFILE
      SUBROUTINE USER_VEL_PROF_Z
     &( VEL_PROF_Z, I , IPOIN2 , IPLAN , IOPT)
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC3D
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(INOUT) :: VEL_PROF_Z
      INTEGER          , INTENT(IN) :: I,IPOIN2,IPLAN,IOPT
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!-----------------------------------------------------------------------
!
!
      WRITE(LU,*) 'USER DEFINE PROFILE MISSING IN USER_VEL_PROF_Z'
      CALL PLANTE(1)
      STOP
!
!-----------------------------------------------------------------------
!
      RETURN
      END

