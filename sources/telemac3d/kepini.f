!> @brief INITIALISES K AND EPSILON.
!!
!! @param[in,out] AK     TURBULENT ENERGY
!! @param[in,out] EP     TURBULENT DISSIPATION
!! @param[in]     U      COMPONENT OF VELOCITY
!! @param[in]     V      COMPONENT OF VELOCITY
!! @param[in]     Z      ELEVATION OF REAL 3D MESH POINTS
!! @param[in]     ZF     ELEVATION OF BOTTOM
!! @param[in]     NPOIN2 NUMBER OF POINTS IN 2D
!! @param[in]     NPLAN  NUMBER OF PLANES IN THE 3D MESH OF PRISMS
!! @param[in]     DNUVIH COEFFICIENT FOR HORIZONTAL DIFFUSION OF VELOCITIES
!! @param[in]     DNUVIV COEFFICIENT FOR VERTICAL DIFFUSION OF VELOCITIES
!! @param[in]     KARMAN KARMAN CONSTANT
!! @param[in]     CMU    CONSTANT FOR MODELE K-EPSILON MODEL
!! @param[in]     KMIN   MINIMUM VALUE FOR K WHEN CLIPPING
!! @param[in]     EMIN   MINIMUM VALUE FOR EPSILON WHEN CLIPPING
      SUBROUTINE KEPINI
     &(AK,EP,U,V,Z,ZF,NPOIN2,NPLAN,DNUVIH,DNUVIV,KARMAN,CMU,KMIN,EMIN)
!
      USE INTERFACE_TELEMAC3D, EX_KEPINI => KEPINI
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)            :: NPOIN2,NPLAN
      DOUBLE PRECISION, INTENT(INOUT):: AK(NPOIN2,NPLAN)
      DOUBLE PRECISION, INTENT(INOUT):: EP(NPOIN2,NPLAN)
      DOUBLE PRECISION, INTENT(IN)   :: U(NPOIN2,NPLAN), V(NPOIN2,NPLAN)
      DOUBLE PRECISION, INTENT(IN)   :: Z(NPOIN2,NPLAN)
      DOUBLE PRECISION, INTENT(IN)   :: ZF(NPOIN2)
      DOUBLE PRECISION, INTENT(IN)   :: KARMAN, DNUVIH, DNUVIV
      DOUBLE PRECISION, INTENT(IN)   :: CMU
      DOUBLE PRECISION, INTENT(IN)   :: KMIN, EMIN
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IPOIN2,IPLAN
!
!-----------------------------------------------------------------------
!
!     BY DEFAULT NO INITIAL TURBULENCE
!
      DO IPOIN2 = 1,NPOIN2
        DO IPLAN = 1,NPLAN
          AK(IPOIN2,IPLAN) = KMIN
          EP(IPOIN2,IPLAN) = EMIN
        ENDDO
      ENDDO

      ! USER UPDATE
      CALL USER_KEPINI
     &(AK,EP,U,V,Z,ZF,NPOIN2,NPLAN,DNUVIH,DNUVIV,KARMAN,CMU,KMIN,EMIN)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
