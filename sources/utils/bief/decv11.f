!> @brief IDENTIFIES TIDAL FLATS.
!!        DRYING ELEMENT : TETA = 0,
!!        NORMAL ELEMENT : TETA = 1.
!!        THE CRITERION FOR DRYING ELEMENTS IS THAT OF
!!        J.-M. JANIN : BOTTOM ELEVATION OF A POINT IN AN
!!        ELEMENT BEING HIGHER THAN THE FREE SURFACE
!!        ELEVATION OF ANOTHER.
!!
!! @param[out]    TETA   STATES IF AN ELEMENT IS DRY OR NOT
!! @param[in]     SL     FREE SURFACE
!! @param[in]     ZF     BOTTOM ELEVATION
!! @param[in]     IKLE   CONNECTIVITY TABLE
!! @param[in]     NELEM  NUMBER OF ELEMENTS IN THE MESH
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS IN THE MESH
      SUBROUTINE DECV11
     &(TETA,SL,ZF,IKLE,NELEM,NELMAX)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER         , INTENT(IN)  :: NELEM,NELMAX
      INTEGER         , INTENT(IN)  :: IKLE(NELMAX,*)
      DOUBLE PRECISION, INTENT(OUT) :: TETA(NELEM)
      DOUBLE PRECISION, INTENT(IN)  :: SL(*),ZF(*)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM
!
      DOUBLE PRECISION SL1,SL2,SL3,ZF1,ZF2,ZF3
!
      INTRINSIC MAX,MIN
!
!-----------------------------------------------------------------------
!
      DO IELEM = 1 , NELEM
!
        SL1 = SL(IKLE(IELEM,1))
        SL2 = SL(IKLE(IELEM,2))
        SL3 = SL(IKLE(IELEM,3))
!
        ZF1 = ZF(IKLE(IELEM,1))
        ZF2 = ZF(IKLE(IELEM,2))
        ZF3 = ZF(IKLE(IELEM,3))
!
        IF(MAX(ZF1,ZF2,ZF3).GT.MIN(SL1,SL2,SL3)) THEN
          TETA(IELEM) = 0.D0
        ELSE
          TETA(IELEM) = 1.D0
        ENDIF
!
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
