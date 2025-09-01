!> @brief DISCHARGE LAW FOR A DRY WEIR.
!!
!! @param[in]     YAM UPSTREAM ELEVATION
!! @param[in]     YS  ELEVATION OF WEIR
!! @param[in]     PHI DISCHARGE COEFFICIENT OF WEIR
!! @param[in,out] DEB DISCHARGE OF WEIR
!! @param[in]     G   GRAVITY
      SUBROUTINE LOIDEN
     &(YAM,YS,PHI,DEB,G)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(INOUT) :: DEB
      DOUBLE PRECISION, INTENT(IN)    :: G,YAM,PHI,YS
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTRINSIC SQRT
!
!-----------------------------------------------------------------------
!
      IF(YAM.GT.YS) THEN
        DEB=PHI*SQRT(2.D0*G)*(YAM-YS)**1.5D0
      ELSE
        DEB=0.D0
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
