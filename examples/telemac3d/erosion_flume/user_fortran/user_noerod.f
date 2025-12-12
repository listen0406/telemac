!> @brief USER FIXES THE NON-ERODABLE BED ELEVATION ZR.
!!
!! @note METHODS OF TREATMENT OF NON-ERODABLE BEDS CAN LEAD TO ZF.
!!       CHOOSE TO SMOOTH THE SOLUTION WITH NLISS > 0.
!!
!! @warning EXTRACTED FROM SISYPHE. TO BE REMOVED WHEN SEDI-3D
!!          IS REPLACED BY GAIA.
!!
!! @param[in]     H     WATER DEPTH
!! @param[in]     ZF    BED LEVEL
!! @param[in,out] ZR    RIGID BED LEVEL
!! @param[in]     Z     FREE SURFACE
!! @param[in]     X     ABSCISSAE OF 2D POINTS
!! @param[in]     Y     ORDINATES OF 2D POINTS
!! @param[in]     NPOIN NUMBER OF 2D POINTS
!! @param[in]     CHOIX SELECTED METHOD FOR THE TREATMENT OF RIGID BEDS
!! @param[in,out] NLISS NUMBER OF SMOOTHINGS
      SUBROUTINE USER_NOEROD
     & (H , ZF , ZR , Z , X , Y , NPOIN , CHOIX , NLISS )
!
      USE BIEF
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN):: NPOIN , CHOIX
      INTEGER, INTENT(INOUT):: NLISS
!
      DOUBLE PRECISION, INTENT(IN)::  Z(NPOIN) , ZF(NPOIN)
      DOUBLE PRECISION , INTENT(IN)::  X(NPOIN) , Y(NPOIN), H(NPOIN)
      DOUBLE PRECISION , INTENT(INOUT)::  ZR(NPOIN)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!-----------------------------------------------------------------------
!
      CALL OV('X=Y     ', X=ZR, Y=ZF, DIM1=NPOIN)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
