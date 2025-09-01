!> @brief COMPUTES THE ANGLES OF RESONANT VECTORS IN THE CASE
!!        OF THE STANDARD INTERACTION CONFIGURATION - DIA METHOD
!!        PROPOSED BY HASSELMANN AND HASSELMANN (1985).
!!
!! @note PROCEDURE SPECIFIC TO THE CASE WHERE THE DIRECTIONS
!!       ARE EVENLY DISTRIBUTED OVER [0;2.PI].
!!
!!       THE ANGLES DTPLUS AND DTMOIN ARE IN DEGREES AND ARE BOTH
!!       POSITIVE BY CONVENTION.
!!
!! @par Reference
!! HASSELMANN S., HASSELMANN K. ET AL.(1985) :
!! "COMPUTATIONS AND PARAMETERIZATIONS OF THE NONLINEAR
!!  ENERGY TRANSFER IN GRAVITY-WAVE SPECTRUM. PART2 :
!!  PARAMETERIZATIONS OF THE NONLINEAR ENERGY TRANSFER
!!  FOR APPLICATION IN WAVE MODELS". JPO, VOL 15, PP 1378-1391.
!!
!! @param[in]     XLAMD  DIA STANDARD CONFIGURATION LAMBDA COEFFICIENT
!! @param[in,out] DTPLUS ANGLE ASSOCIATED TO THE FREQUENCY (1+XLAMD).FREQ
!! @param[in,out] DTMOIN ANGLE ASSOCIATED TO THE FREQUENCY (1-XLAMD).FREQ
      SUBROUTINE ANGLES
     &( XLAMD , DTPLUS, DTMOIN)
!
      USE DECLARATIONS_TOMAWAC, ONLY : RADDEG
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_TOMAWAC, EX_ANGLES => ANGLES
      IMPLICIT NONE
!
!.....VARIABLES IN ARGUMENT
!     """""""""""""""""""""
      DOUBLE PRECISION, INTENT(IN)    :: XLAMD
      DOUBLE PRECISION, INTENT(INOUT) :: DTPLUS, DTMOIN
!
!.....LOCAL VARIABLES
!     """"""""""""""""""
      DOUBLE PRECISION AUX
!
!
!.....1. CHECKS THAT LAMBDA RANGES BETWEEN 0 AND 0.5.
!     """"""""""""""""""""""""""""""""""""""""""""""""""""""
!
      IF(XLAMD.LT.0.D0.OR.XLAMD.GT.0.5D0) THEN
        WRITE(LU,1002) XLAMD
        CALL PLANTE(1)
        STOP
      ENDIF
!
!.....2. COMPUTES TETA_PLUS (DTPLUS) AND TETA_MOINS (DTMOIN).
!     """""""""""""""""""""""""""""""""""""""""""""""""""""""
      AUX=2.D0*XLAMD*(1.D0+XLAMD*XLAMD)
      DTPLUS=ACOS( (1.D0+AUX)/(1.D0+XLAMD)**2 )*RADDEG
      DTMOIN=ACOS( (1.D0-AUX)/(1.D0-XLAMD)**2 )*RADDEG
!
!
 1002 FORMAT('/!/-----------------------------------------------/!/'/
     &       '/!/        PROGRAM STOP IN SUBROUTINE ANGLES      /!/'/
     &       '/!/-----------------------------------------------/!/'/
     &       '/!/       THE VALUE OF THE LAMBDA PARAMETER       /!/'/
     &       '/!/             USED IN THE DIA METHOD            /!/'/
     &       '/!/  MUST BE INCLUDED IN THE INTERVAL [ 0. ; 0.5 ]/!/'/
     &       '/!/  THE VALUE HERE IMPOSED IS : ', G11.4,'       /!/'/
     &       '/!/-----------------------------------------------/!/')
!
      RETURN
      END
