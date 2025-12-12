!> @brief COMPUTES THE DISCREPANCY BETWEEN THE WATER HEIGHT AT X=0 
!!        AND THE HEIGHT REQUIRED TO BALANCE THE WIND FORCE.
!!
!! @param[in]     X VALUE AT WHICH THE FUNCTION IS EVALUATED
      DOUBLE PRECISION FUNCTION FUNC
     &(X)
!
      USE DECLARATIONS_TELEMAC2D, ONLY: GRAV
!
      DOUBLE PRECISION A1,A2,LCANAL,X,FVENT,HINI
!
      COMMON/FORFUN/FVENT,LCANAL,HINI
!
!----------------------------------------------------------------------
!
      A1 = 2.D0 * FVENT * LCANAL / GRAV
      A2 = 3.D0 * FVENT * HINI * LCANAL / GRAV
      FUNC = SQRT((A1+X*X)**3) - X**3 - A2
!
!-----------------------------------------------------------------------
!
      RETURN
      END
