!> @brief GIVES THE VERTICAL PROFILE FOR TRACERS.
!!
!! @param[in,out] TRA_PROF_Z
!! @param[in]     I          NUMBER OF THE LIQUID BOUNDARY
!! @param[in]     IPOIN2     2D GLOBAL NUMBER OF POINT CONSIDERED
!! @param[in]     IPLAN      PLAN NUMBER
!! @param[in]     IOPT       OPTION : 0 : USER DEFINED
!!                           2 : ROUSE PROFILE FOR SEDIMENT
!!                           3 : MODIFIED ROUSE PROFILE (VISCOSITY)
!! @param[in]     ITRAC      TRACER NUMBER
      SUBROUTINE USER_TRA_PROF_Z
     &( TRA_PROF_Z, I , IPOIN2 , IPLAN , IOPT , ITRAC )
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
      DOUBLE PRECISION, INTENT(INOUT) :: TRA_PROF_Z
      INTEGER          , INTENT(IN) :: I,IPOIN2,IPLAN,IOPT
      INTEGER          , INTENT(IN) :: ITRAC
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!-----------------------------------------------------------------------
!
      IF(IPLAN.GT.18) THEN
        TRA_PROF_Z = 28.D0
      ELSE
        TRA_PROF_Z = 38.D0
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
