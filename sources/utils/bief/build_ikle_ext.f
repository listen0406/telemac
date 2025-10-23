!> @brief Copy of IKLE2 into a larger array with a larger number of
!!        elements. Values of 1 put in extended area.
!!
!! @note This is used in post_interp (module streamline)
!!
!! @param[in,out] IKLE_EXT EXTENDED IKLE
!! @param[in]     NELMAX   FIRST DIMENSION OF EXTENDED IKLE
!! @param[in]     IKLE     ORIGINAL IKLE
!! @param[in]     NELEM    FIRST DIMENSION OF ORIGINAL IKLE
      SUBROUTINE BUILD_IKLE_EXT
     &(IKLE_EXT,NELMAX,IKLE,NELEM)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)    :: NELMAX,NELEM
      INTEGER, INTENT(IN)    :: IKLE(NELEM,3)
      INTEGER, INTENT(INOUT) :: IKLE_EXT(NELMAX,3)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM
!
!-----------------------------------------------------------------------
!
      DO IELEM=1,NELEM
        IKLE_EXT(IELEM,1)=IKLE(IELEM,1)
        IKLE_EXT(IELEM,2)=IKLE(IELEM,2)
        IKLE_EXT(IELEM,3)=IKLE(IELEM,3)
      ENDDO
!
      IF(NELMAX.GT.NELEM) THEN
        DO IELEM=NELEM+1,NELMAX
          IKLE_EXT(IELEM,1)=1
          IKLE_EXT(IELEM,2)=1
          IKLE_EXT(IELEM,3)=1
        ENDDO
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
