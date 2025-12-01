!> @brief SETS THE CONSTANTS FOR THE SPALART ALLMARAS MODEL.
!!
!! @param[out]    SIGMANU K-EPSILON CONSTANT FOR DIFFUSION OF VISCSA
!! @param[out]    NUMIN   MINIMUM VISCSA IF CLIPPING
!! @param[out]    NUMAX   MAXIMUM VISCSA IF CLIPPING
      SUBROUTINE COSASA
     &(SIGMANU,NUMIN,NUMAX)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(OUT) :: NUMIN,NUMAX
      DOUBLE PRECISION, INTENT(OUT) :: SIGMANU
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      SIGMANU = 2.D0/3.D0
!
!     RANGE OF VALUES USED TO CLIP SA VISCOSITY
!
      NUMIN = 1.D-6
      NUMAX = 1.D6
!    TO BE CONTINUED : BRING HERE CONSTANTS FROM ROUTINE SPALART-ALMARAS.F
!
!-----------------------------------------------------------------------
!
      RETURN
      END
