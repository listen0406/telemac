!> @brief COMPUTES THE TURBULENT VISCOSITY ACCORDING TO K AND EPSILON.
!!
!! @param[in,out] VISC   TURBULENT DIFFUSION
!! @param[in]     AK     TURBULENT KINETIC ENERGY
!! @param[in]     EP     DISSIPATION OF TURBULENT KINETIC ENERGY
!! @param[in]     NPOIN  NUMBER OF POINTS IN THE MESH
!! @param[in]     CMU    CONSTANT OF K-EPSILON MODEL
!! @param[in]     PROPNU LAMINAR VISCOSITY
      SUBROUTINE VISTUR
     &(VISC,AK,EP,NPOIN,CMU,PROPNU)
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)           :: NPOIN
      DOUBLE PRECISION, INTENT(IN)  :: CMU,PROPNU
      TYPE(BIEF_OBJ), INTENT(IN)    :: AK,EP
      TYPE(BIEF_OBJ), INTENT(INOUT) :: VISC
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
!
!-----------------------------------------------------------------------
!
      DO I = 1 , NPOIN
!
        VISC%R(I) = PROPNU + CMU * AK%R(I)**2 / EP%R(I)
!
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
