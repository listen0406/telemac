!> @brief COMPUTES THE TURBULENT VISCOSITY ACCORDING TO SPALART ALLMARAS.
!!
!! @param[in,out] VISC   TURBULENT DIFFUSION
!! @param[in]     VISCSA SPALART ALLAMRAS VISCOSITY
!! @param[in]     NPOIN  NUMBER OF POINTS IN THE MESH
!! @param[in]     PROPNU LAMINAR VISCOSITY
      SUBROUTINE VISTURSA
     &(VISC, VISCSA,NPOIN,PROPNU)
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_TELEMAC2D, EX_VISTURSA => VISTURSA
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER         , INTENT(IN)    :: NPOIN
      DOUBLE PRECISION, INTENT(IN)    :: PROPNU
      TYPE(BIEF_OBJ)  , INTENT(IN)    :: VISCSA
      TYPE(BIEF_OBJ)  , INTENT(INOUT) :: VISC
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER           I
      DOUBLE PRECISION  FV1,CHI3,CV13,PROPNU2
!
!-----------------------------------------------------------------------
!
!     REPERE CV1
      CV13    =7.1D0**3
      PROPNU2=1.D-6
!
      DO I=1,NPOIN
        CHI3 = (VISCSA%R(I)/PROPNU2)**3
        FV1  = CHI3/(CHI3+CV13)
        VISC%R(I) = PROPNU + VISCSA%R(I)*FV1
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
