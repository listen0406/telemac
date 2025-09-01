!> @brief COMPUTES BED SHEAR STRESS FOR WAQTEL.
!!
!! @param[in]     CF      FRICTION COEFFICIENT
!! @param[in]     DENSITY DENSITY
!! @param[in,out] TAUB    BED SHEAR STRESS
!! @param[in]     NPOIN   TOTAL NUMBER OF MESH NODES
!! @param[in]     UN      U COMPONENT OF THE VELOCITY
!! @param[in]     VN      V COMPONENT OF THE VELOCITY
      SUBROUTINE TAUB_WAQTEL
     &(CF,DENSITY,TAUB,NPOIN,UN,VN)
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_WAQTEL, EX_TAUB_WAQTEL => TAUB_WAQTEL
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER          , INTENT(IN)    :: NPOIN
      DOUBLE PRECISION , INTENT(IN)    :: DENSITY
      TYPE(BIEF_OBJ)   , INTENT(IN)    :: CF,UN,VN
      TYPE(BIEF_OBJ)   , INTENT(INOUT) :: TAUB
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
      DOUBLE PRECISION CC
!
!-----------------------------------------------------------------------
!
!     TOB=0.5*RHO*CF*U^2
!
      CC=0.5D0*DENSITY
!
      CALL CPSTVC(CF,TAUB)
!
      DO I=1,NPOIN
        TAUB%R(I)=CC*CF%R(I)*(UN%R(I)**2+VN%R(I)**2)
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END

