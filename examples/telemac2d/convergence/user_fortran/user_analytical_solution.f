!> @brief Analytical solution for error_computation
!!
!! @param[in]     F          FIELD FOR ERROR COMPUTATION
!! @param[in]     MESH       COARSER MESH CONTAINING THE SIMULATION RESULTS
!! @param[in,out] FINEMESH   FINE MESH ON WHICH ERRORS ARE COMPUTED
!! @param[in]     NELMAX
!! @param[in]     NPOIN
!! @param[in]     CORRESP
!! @param[in]     RLEVELS
!! @param[in]     NLEVEL
!! @param[in]     IKLE
!! @param[in]     FINEIKLE
!! @param[in,out] ANALYTICAL
      SUBROUTINE USER_ANALYTICAL_SOLUTION
     &(F,MESH,FINEMESH,NELMAX,NPOIN,CORRESP,RLEVELS,NLEVEL,
     & IKLE,FINEIKLE,ANALYTICAL)
!
      USE BIEF
      USE INTERFACE_HERMES
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER         , INTENT(IN)       :: NPOIN
      DOUBLE PRECISION, INTENT(IN)       :: F(NPOIN)
      TYPE(BIEF_MESH) , INTENT(IN)       :: MESH
      TYPE(BIEF_MESH) , INTENT(INOUT)    :: FINEMESH
      INTEGER         , INTENT(IN)       :: NELMAX
      INTEGER         , INTENT(IN)       :: RLEVELS
      INTEGER         , INTENT(IN)       :: NLEVEL
      INTEGER         , INTENT(IN)       :: CORRESP(NELMAX,RLEVELS)
!     WARNING, THERE SHOULD BE NDP INSTEAD OF 3
      INTEGER         , INTENT(IN)       :: IKLE(NELMAX*3)
      INTEGER         , INTENT(IN)       :: FINEIKLE(NELMAX*3)
      DOUBLE PRECISION, INTENT(INOUT)    :: ANALYTICAL(*)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION L
      INTEGER I
      DOUBLE PRECISION PI
!
!-----------------------------------------------------------------------
!
      PI = 4.D0*ATAN(1.D0)
      L = 200.D0
!
      DO I=1,FINEMESH%NPOIN
        ANALYTICAL(I) = SIN(2.D0*PI/L*(FINEMESH%X%R(I)-10.D0))
     &                * SIN(2.D0*PI/L*(FINEMESH%Y%R(I)-10.D0))
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
