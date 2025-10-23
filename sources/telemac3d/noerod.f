!> @brief FIXES THE NON-ERODABLE BED ELEVATION ZR.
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
      SUBROUTINE NOEROD
     & (H , ZF , ZR , Z , X , Y , NPOIN , CHOIX , NLISS )
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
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
!     INTEGER I
!
!---------------------
! RIGID BEDS POSITION
!---------------------
!
!     DEFAULT VALUE: ZR=ZF-100.D0
!
      CALL OV('X=Y+C   ', X=ZR, Y=ZF, C=-100.D0, DIM1=NPOIN)
!
!------------------
! SMOOTHING OPTION
!------------------
!
!     NLISS : NUMBER OF SMOOTHING IF  (ZF - ZR ) NEGATIVE
!             DEFAULT VALUE : NLISS = 0 (NO SMOOTHING)
!
      NLISS = 0
!
!--------------------------------------------------
! CONTROL (CAN BE ACTIVATED IF ZR USER DEFINED...)
!--------------------------------------------------
!
!     DO I=1,NPOIN
!       IF(ZR(I).GT.ZF(I)) THEN
!         WRITE(LU,*) 'POINT ',I,' NON ERODABLE BED HIGHER THAN BED'
!         CALL PLANTE(1)
!         STOP
!       ENDIF
!     ENDDO
!
!-----------------------------------------------------------------------
!
      ! USER FUNCTION
      CALL USER_NOEROD
     & (H , ZF , ZR , Z , X , Y , NPOIN , CHOIX , NLISS )
!
!-----------------------------------------------------------------------
!
      RETURN
      END
