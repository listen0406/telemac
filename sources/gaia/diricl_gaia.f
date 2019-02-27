!                    *****************
                     SUBROUTINE DIRICL_GAIA
!                    *****************
!
     &( ZF1 , ZF , EBOR , LIEBOR , NBOR , NPOIN  , NPTFR  , KENT )
!
!***********************************************************************
! GAIA
!***********************************************************************
!
!>@brief Determines the boundary conditions on e
!!       for dirichlet points.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param[in,out] EBOR   Evolution of boundary points
!>@param[in]     KENT   Convention for liquid input with prescribed value
!>@param[in,out] LIEBOR Boundary condition type over e
!>@param[in]     NBOR   Global number of boundary point
!>@param[in]     NPOIN  Number of points
!>@param[in]     NPTFR  Number of boundary points
!>@param[in]     ZF     Elevation of bottom
!>@param[in,out] ZF1    Elevation of bottom
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN):: KENT,NPOIN,NPTFR
      INTEGER, INTENT(IN):: NBOR(NPTFR)
      INTEGER, INTENT(IN):: LIEBOR(NPTFR)
!
      DOUBLE PRECISION, INTENT(IN)::  ZF(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT):: ZF1(NPOIN)
      DOUBLE PRECISION, INTENT(IN) :: EBOR(NPTFR)
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER K, N
!
!-----------------------------------------------------------------------
!
      DO K=1,NPTFR
!
        N = NBOR(K)
!
        IF (LIEBOR(K).EQ.KENT) THEN
          ZF1(N)   = EBOR(K)+ZF(N)
        ENDIF
!
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE DIRICL_GAIA
