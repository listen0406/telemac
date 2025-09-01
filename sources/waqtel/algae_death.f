!> @brief COMPUTES THE DISAPPEARANCE RATE OF ALGAE
!!
!! @param[in,out] ALD   ALGAE DEATH
!! @param[in,out] MP    DISAPPEAANCE RATE OF ALGAL BIOMASS AT 20 DEG C
!! @param[in]     CMOR  COEFFICIENTS OF ALGAE DEATH RATE AT 20C
!! @param[in]     TRR   TRACER (PHYTOPLANCTOPN BIOMASS)
!! @param[in]     TRESP RESPIRATION RATE OF ALGAL BIOMASS
!! @param[in]     GT    EFFECT OF TEMPERATURE ON ALGAE GROWTH
!!                      GT=T/20,  T: WATER TEMPERATURE
!! @param[in]     TOX   COEFFICIENT OF WATER TOXICITY
!! @param[in]     NPOIN NUMBER OF NODES
      SUBROUTINE ALGAE_DEATH
     &(ALD,MP,CMOR,TRR,TRESP,GT,TOX,NPOIN )
!
      USE BIEF
      USE INTERFACE_WAQTEL, EX_ALGAE_DEATH=>ALGAE_DEATH
      USE DECLARATIONS_SPECIAL
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER         , INTENT(IN   ) :: NPOIN
      DOUBLE PRECISION, INTENT(IN   ) :: CMOR(2),TRR(NPOIN),TOX,TRESP
      DOUBLE PRECISION, INTENT(INOUT) :: ALD(NPOIN),MP(NPOIN)
      TYPE(BIEF_OBJ)  , INTENT(IN   ) :: GT
!     LOCAL VARIABLES
      INTEGER I
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DO I=1,NPOIN
        MP(I) = CMOR(1)+CMOR(2)*TRR(I)+TOX
        ALD(I)= GT%R(I)*(MP(I)+TRESP)
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
