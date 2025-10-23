!> @brief MASKS DRY ELEMENTS (MASKS TIDAL FLATS).
!!
!! @verbatim
!!    SIMPLE ALGORITHM: AN ELEMENT IS DRY IF ONE OF ITS DEPTHS IS
!!                      LESS THAN HMIN
!!    USED BY GAIA (IN THIS CASE THE DEPTH IS GIVEN BY TELEMAC, SO
!!    A SOPHISTICATED ALGORITHM TO PRESERVE THE DYNAMICS OF FLOODING
!!    IS NOT NEEDED)
!! @endverbatim
!!
!! @param[in,out] MASKEL MASKING OF ELEMENTS
!!                       =1. : NORMAL   =0. : MASKED ELEMENT
!! @param[in]     HN     WATER DEPTH AT TIME N
!! @param[in]     HMIN   MINIMUM VALUE OF DEPTH
!! @param[in]     IKLE   CONNECTIVITY TABLE
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NPOIN  NUMBER OF POINTS
      SUBROUTINE MASKTF
     &(MASKEL,HN,HMIN,IKLE,NELEM,NPOIN)
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NELEM,NPOIN
      INTEGER, INTENT(IN)             :: IKLE(NELEM,3)
      DOUBLE PRECISION, INTENT(IN)    :: HN(NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: HMIN
      DOUBLE PRECISION, INTENT(INOUT) :: MASKEL(NELEM)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM,I1,I2,I3
!
!-----------------------------------------------------------------------
!
      DO IELEM = 1,NELEM
        I1 = IKLE(IELEM,1)
        I2 = IKLE(IELEM,2)
        I3 = IKLE(IELEM,3)
        IF(HN(I1).LE.HMIN.OR.HN(I2).LE.HMIN.OR.HN(I3).LE.HMIN) THEN
          MASKEL(IELEM) = 0.D0
        ENDIF
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
