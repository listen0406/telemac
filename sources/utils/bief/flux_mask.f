!> @brief MASKS THE FLUXES BY SEGMENT USING THE MASKS OF
!!        THE SEGMENT ENDS.
!!
!! @param[in,out] FXMAT  MATRIX FOR STORING THE FLUXES
!! @param[in]     NSEG   NUMBER OF SEGMENTS
!! @param[in]     GLOSEG FIRST AND SECOND POINT OF SEGMENTS
!! @param[in]     SIZGLO FIRST DIMENSION OF GLOSEG
!! @param[in]     MASKPT MASKING PER POINT
!!                       =1. : NORMAL   =0. : MASKED
      SUBROUTINE FLUX_MASK
     &(FXMAT,NSEG,GLOSEG,SIZGLO,MASKPT)
!
      USE BIEF, EX_FLUX_MASK => FLUX_MASK
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NSEG,SIZGLO
      INTEGER, INTENT(IN)             :: GLOSEG(SIZGLO,2)
      DOUBLE PRECISION, INTENT(INOUT) :: FXMAT(NSEG)
      DOUBLE PRECISION, INTENT(IN)    :: MASKPT(*)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
!
!-----------------------------------------------------------------------
!
      DO I = 1,NSEG
        FXMAT(I) = FXMAT(I) * MASKPT(GLOSEG(I,1)) * MASKPT(GLOSEG(I,2))
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
