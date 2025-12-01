!> @brief COMPUTES THE GROWTH RATE OF ALGAE
!!
!! @param[in,out] ALG   ALGAE GROWTH
!! @param[in]     CMAX  MAXIMAL GROWTH RATE AT 20C
!! @param[in]     RAY   EFFECT OF SUNSHINE in [0,1]
!! @param[in]     GT    EFFECT OF TEMPERATURE ON ALGAE GROWTH
!!                      GT=T/20,  T: WATER TEMPERATURE
!! @param[in]     NUTR  EFFECT OF PHOSPHORED AND NITROGENIOUS NUTRIMENTS
!! @param[in]     TOX   COEFFICIENT OF WATER TOXICITY
!! @param[in]     NPOIN
      SUBROUTINE ALGAE_GROWTH
     &(ALG,CMAX,RAY,GT,NUTR,TOX,NPOIN )
!
      USE BIEF
      USE INTERFACE_WAQTEL, EX_ALGAE_GROWTH => ALGAE_GROWTH
      USE DECLARATIONS_SPECIAL
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER         , INTENT(IN   ) :: NPOIN
      DOUBLE PRECISION, INTENT(IN   ) :: CMAX,RAY(NPOIN),NUTR(NPOIN),TOX
      DOUBLE PRECISION, INTENT(INOUT) :: ALG(NPOIN)
      TYPE(BIEF_OBJ)   , INTENT(IN  ) :: GT
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
!
      DO I=1,NPOIN
        ALG(I)=CMAX*RAY(I)*GT%R(I)*NUTR(I)*TOX
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
