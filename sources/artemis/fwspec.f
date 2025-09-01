!> @brief SPECIFIES THE BOTTOM FRICTION COEFFICIENT
!!        IF IT IS VARIABLE IN SPACE.
!!
!! @param[in,out] FW     BOTTOM FRICTION FACTOR
!! @param[in]     FWCOEF CONSTANT FRICTION FACTOR IMPOSED
!! @param[in]     X      ABSCISSAE OF THE MESH POINTS
!! @param[in]     Y      ORDINATES OF THE MESH POINTS
!! @param[in]     NPOIN  NUMBER OF POINTS
!! @param[in]     PRIVE  PRIVATE TABLE DEFINED IN PRINCI
!! @param[in]     ZF     BOTTOM
      SUBROUTINE FWSPEC
     &(FW,FWCOEF,X,Y,NPOIN,PRIVE,ZF)
!
      USE BIEF
      USE INTERFACE_ARTEMIS, EX_FWSPEC => FWSPEC
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPOIN
      DOUBLE PRECISION, INTENT(INOUT) :: FW(NPOIN)
      DOUBLE PRECISION, INTENT(IN) :: X(NPOIN),Y(NPOIN)
      DOUBLE PRECISION, INTENT(IN) :: ZF(NPOIN),FWCOEF
      TYPE(BIEF_OBJ), INTENT(IN) :: PRIVE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!-----------------------------------------------------------------------
!
!     HERE THE FRICTION COEFFICIENT IS CONSTANT
!
      CALL OV('X=C     ', X=FW, C=FWCOEF, DIM1=NPOIN)
!
      CALL USER_FWSPEC(FW,FWCOEF,X,Y,NPOIN,PRIVE,ZF)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
