!> @brief PREPARES THE BOUNDARY CONDITIONS FOR TREATMENT BY THOMPSON.
!!
!! @details
!! UBOR, VBOR, HBOR, TBOR ARE INITIALISED HERE WITH VALUES AT TIME N
!! AFTER BORD, THESE ARRAYS THEREFORE CONTAIN EITHER THE VALUE AT
!! TIME N OR THE IMPOSED VALUE.
!! STORES H IN A TEMPORARY ARRAY TO SAVE ITS VALUE AT
!! THE BOUNDARY AT TIME N (MODIFIED IN BORD).
!!
!! @param[in,out] HBOR   PRESCRIBED DEPTH
!! @param[in,out] UBOR   PRESCRIBED BOUNDARY CONDITION ON VELOCITY U
!! @param[in,out] VBOR   PRESCRIBED BOUNDARY CONDITION ON VELOCITY V
!! @param[in,out] TBOR   BLOCK OF IMPOSED TRACERS AT BOUNDARIES
!! @param[in]     U      X-COMPONENT OF VELOCITY
!! @param[in]     V      Y-COMPONENT OF VELOCITY
!! @param[in]     H      WATER DEPTH AT TIME N
!! @param[in,out] HN     PROPAGATION DEPTH (OPTION H-U)
!! @param[in]     T      BLOCK OF TRACERS AT TIME N
!! @param[in]     NBOR   GLOBAL NUMBER OF BOUNDARY POINTS
!! @param[in]     NPOIN  NUMBER OF POINTS
!! @param[in]     NPTFR  NUMBER OF BOUNDARY POINTS
!! @param[in]     NTRAC  NUMBER OF TRACERS
!! @param[in]     NFRLIQ NUMBER OF LIQUID BOUNDARIES
!! @param[in]     FRTYPE
!! @param[in]     NUMLIQ
      SUBROUTINE PREBOR
     &(HBOR,UBOR,VBOR,TBOR,U,V,H,HN,T,NBOR,NPOIN,NPTFR,NTRAC,NFRLIQ,
     & FRTYPE,NUMLIQ)
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NPOIN,NPTFR,NFRLIQ,NTRAC
      INTEGER, INTENT(IN)             :: NBOR(NPTFR)
      INTEGER, INTENT(IN)             :: NUMLIQ(NPTFR),FRTYPE(NFRLIQ)
      DOUBLE PRECISION, INTENT(IN)    :: U(NPOIN),V(NPOIN),H(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: HBOR(NPTFR),UBOR(NPTFR)
      DOUBLE PRECISION, INTENT(INOUT) :: VBOR(NPTFR)
      DOUBLE PRECISION, INTENT(INOUT) :: HN(NPOIN)
      TYPE(BIEF_OBJ)  , INTENT(IN)    :: T
      TYPE(BIEF_OBJ)  , INTENT(INOUT) :: TBOR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER K,ITRAC,IFRLIQ
!
!-----------------------------------------------------------------------
!
!  LOOP ON THE LIQUID BOUNDARIES
!
      IF(NFRLIQ.GT.0) THEN
!
      DO K= 1 , NPTFR
        IFRLIQ=NUMLIQ(K)
        IF(IFRLIQ.NE.0) THEN
          IF(FRTYPE(IFRLIQ).EQ.2) THEN
            UBOR(K)=U(NBOR(K))
            VBOR(K)=V(NBOR(K))
            HBOR(K)=H(NBOR(K))
            IF(NTRAC.GT.0) THEN
              DO ITRAC=1,NTRAC
                TBOR%ADR(ITRAC)%P%R(K)=T%ADR(ITRAC)%P%R(NBOR(K))
              ENDDO
            ENDIF
          ENDIF
        ENDIF
      ENDDO
!
      ENDIF
!
      CALL OV('X=Y     ', X=HN, Y=H, DIM1=NPOIN)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
