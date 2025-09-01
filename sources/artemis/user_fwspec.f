!> @brief SPECIFIES THE BOTTOM FRICTION COEFFICIENT
!!        IF IT IS VARIABLE IN SPACE.
!!
!! @warning THIS SUBROUTINE IS MERELY AN EXAMPLE;
!!          MUST BE CODED BY THE USER
!!
!! @param[in,out] FW     BOTTOM FRICTION FACTOR
!! @param[in]     FWCOEF CONSTANT FRICTION FACTOR IMPOSED
!! @param[in]     X      ABSCISSAE OF THE MESH POINTS
!! @param[in]     Y      ORDINATES OF THE MESH POINTS
!! @param[in]     NPOIN  NUMBER OF POINTS
!! @param[in]     PRIVE  PRIVATE TABLE DEFINED IN PRINCI
!! @param[in]     ZF     BOTTOM
      SUBROUTINE USER_FWSPEC
     &(FW,FWCOEF,X,Y,NPOIN,PRIVE,ZF)
!
      USE BIEF
      USE INTERFACE_ARTEMIS, EX_USER_FWSPEC => USER_FWSPEC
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
!
!-----------------------------------------------------------------------
!
      RETURN
      END

