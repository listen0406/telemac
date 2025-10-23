!> @brief COMPUTES LNUT: EFFECTS OF PHOSPHORIOUS AND NITROGENIOUS
!!        NUTRIMENTS ON ALGAE GROWTH
!!
!! @param[in,out] LNUT  NUTRIMENTS EFFECT ON ALGAE GROWTH
!! @param[in]     TRR   TRACER (CAN BE PHY: PHYTOPLAKTONIC BIOMASS)
!! @param[in]     NPOIN TOTAL NUMBER OF MESH NODES
!! @param[in]     IPO4  INDEX OF PO4 IN TRR
!! @param[in]     INO3  INDEX OF NO3 IN TRR
!! @param[in]     KP    CONSTANT OF HALF-SATURATION WITH NITROGEN
!! @param[in]     KN    CONSTANT OF SEMI-SATURATION WITH PHOSPHATE
      SUBROUTINE NUTEFF
     &(LNUT,TRR,NPOIN,IPO4,INO3,KP,KN)
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_WAQTEL, EX_NUTEFF => NUTEFF
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER         , INTENT(IN)    :: NPOIN,IPO4,INO3
      DOUBLE PRECISION, INTENT(IN)    :: KN,KP
      DOUBLE PRECISION, INTENT(INOUT) :: LNUT(NPOIN)
      TYPE(BIEF_OBJ)  , INTENT(IN)    :: TRR
!     LOCAL VARIABLES
      INTEGER                    :: KK
      INTRINSIC MIN
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!
      DO KK=1,NPOIN
        LNUT(KK)= MIN(TRR%ADR(IPO4)%P%R(KK)/(KP+TRR%ADR(IPO4)%P%R(KK)),
     &                TRR%ADR(INO3)%P%R(KK)/(KN+TRR%ADR(INO3)%P%R(KK)))
      ENDDO
!
      RETURN
      END
!
!-----------------------------------------------------------------------
!
