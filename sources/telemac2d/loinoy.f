!> @brief DISCHARGE LAW FOR A WET WEIR.
!!
!! @param[in]     YAM UPSTREAM ELEVATION
!! @param[in]     YAV DOWNSTREAM ELEVATION
!! @param[in]     YS  ELEVATION OF WEIR
!! @param[in]     PHI DISCHARGE COEFFICIENT OF WEIR
!! @param[in,out] DEB DISCHARGE OF WEIR
!! @param[in]     G   GRAVITY
      SUBROUTINE LOINOY
     &(YAM,YAV,YS,PHI,DEB,G)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(INOUT) :: DEB
      DOUBLE PRECISION, INTENT(IN)    :: G,YAM,YAV,PHI,YS
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IF(YAM.LT.YS.AND.YAV.LT.YS) THEN
        DEB=0.D0
      ELSE
        DEB=2.598D0*PHI*SQRT(2.D0*G)*(YAV-YS)*SQRT(YAM-YAV)
!           2.598D0 IS THE INVERSE OF SQRT(1/3)*2/3
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
