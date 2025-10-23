!> @brief MODELS EROSION
!!        (WITHIN MULTI-LAYER CONSOLIDATION MODEL).
!!        THE USER PROVIDES THE LAW DEFINING THE CRITICAL
!!        EROSION VELOCITY AS A FUNCTION OF THE CONCENTRATION.
!!        THE EROSION LAW CAN BE CHANGED BY THE USER
!!        (PARTHENIADES FORMULATION BY DEFAULT).
!!
!! @param[in]     S3D_CONC   CONCENTRATION OF BED LAYER
!! @param[in,out] S3D_EPAI   THICKNESS OF SOLID BED LAYER
!!                           (S3D_EPAI=DZ/(1+S3D_IVIDE), DZ total bed thickness)
!! @param[in,out] S3D_FLUER  EROSION  FLUX
!! @param[in]     TOB        BOTTOM FRICTION
!! @param[in]     S3D_MPART  EMPIRICAL COEFFICIENT (PARTHENIADES)
!! @param[in]     DT         TIME STEP
!! @param[in]     NPOIN2     NUMBER OF POINTS IN 2D
!! @param[in,out] S3D_NCOUCH NUMBER OF LAYERS WITHIN THE BED
!!                           (S3D_GIBSONMODEL)
!! @param[in]     S3D_TOCE   CRITICAL EROSION SHEAR STRESS
!! @param[in]     HN         DEPTH AT TIME N
!! @param[in]     HMIN       MINIMAL VALUE FOR DEPTH
!! @param[in]     S3D_MIXTE  LOGICAL, MIXED SEDIMENTS OR NOT
!! @param[in]     S3D_EPAICO THICKNESS OF COHESIVE SUB-LAYER
      SUBROUTINE ERODC
     &( S3D_CONC, S3D_EPAI, S3D_FLUER, TOB    ,
     &  S3D_MPART, DT     , NPOIN2 , S3D_NCOUCH,S3D_TOCE, HN, HMIN,
     &  S3D_MIXTE, S3D_EPAICO)
!
      USE BIEF
      USE INTERFACE_TELEMAC3D, EX_ERODC => ERODC
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER,          INTENT(IN)    :: NPOIN2,S3D_NCOUCH
      DOUBLE PRECISION, INTENT(IN)    :: S3D_CONC(NPOIN2,S3D_NCOUCH)
      DOUBLE PRECISION, INTENT(IN)    :: HN(NPOIN2)
      DOUBLE PRECISION, INTENT(IN)    :: S3D_TOCE(NPOIN2,S3D_NCOUCH)
      DOUBLE PRECISION, INTENT(INOUT) :: S3D_EPAI(NPOIN2,S3D_NCOUCH)
      DOUBLE PRECISION, INTENT(IN)    :: S3D_EPAICO(*)
      DOUBLE PRECISION, INTENT(INOUT) :: S3D_FLUER(NPOIN2)
      DOUBLE PRECISION, INTENT(IN)    :: TOB(NPOIN2)
      LOGICAL,          INTENT(IN)    :: S3D_MIXTE
      DOUBLE PRECISION, INTENT(IN)    :: S3D_MPART,DT,HMIN
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IC,IPOIN
      DOUBLE PRECISION QS,TEMPS,QERODE,FLUER_LOC
      INTRINSIC MIN,MAX
!
!-----------------------------------------------------------------------
!
      IF(S3D_MIXTE) THEN
!
        DO IPOIN=1,NPOIN2
          IF(HN(IPOIN).LT.HMIN) THEN
            QERODE=0.D0
          ELSEIF(TOB(IPOIN).GT.S3D_TOCE(IPOIN,1)) THEN
!           EROSION OF TOP LAYER IF TOB > CRITICAL SHEAR STRESS
            FLUER_LOC=S3D_MPART*(TOB(IPOIN)-S3D_TOCE(IPOIN,1))/
     &                              MAX(S3D_TOCE(IPOIN,1),1.D-20)
!           LIMITING LARGE VALUES IN VIEW OF AVAILABLE SEDIMENT
            QERODE=MIN(FLUER_LOC*DT,S3D_CONC(IPOIN,1)*S3D_EPAICO(IPOIN))
          ELSE
            QERODE=0.D0
          ENDIF
          S3D_FLUER(IPOIN)=QERODE/DT
        ENDDO
!
      ELSE
!
        DO IPOIN=1,NPOIN2
!
          S3D_FLUER(IPOIN) = 0.D0
          IF(HN(IPOIN).LT.HMIN) CYCLE
!
!         TEMPS: TIME COUNTER FOR EROSION
          TEMPS=DT
          QERODE=0.D0
!
          DO IC=1, S3D_NCOUCH
            IF(TEMPS.LE.1.D-12) EXIT
!           EROSION OF TOP LAYER IF TOB > CRITICAL SHEAR STRESS
            IF(TOB(IPOIN).GT.S3D_TOCE(IPOIN,IC)) THEN
              FLUER_LOC=S3D_MPART*(TOB(IPOIN)-S3D_TOCE(IPOIN,IC))/
     &                                MAX(S3D_TOCE(IPOIN,IC),1.D-20)
!             LAYER THICKNESS AFTER EROSION ----
              QS=MIN(FLUER_LOC*TEMPS,S3D_CONC(IPOIN,IC)*
     &               S3D_EPAI(IPOIN,IC))
              QERODE=QERODE+QS
!
              IF(QS.GT.1.D-20) THEN
                TEMPS=TEMPS*(1.D0-QS/(FLUER_LOC*TEMPS))
              ELSE
                EXIT
              ENDIF
            ENDIF
          ENDDO
!
!         END OF THE EROSION STEP
!
          S3D_FLUER(IPOIN)=QERODE/DT
!
        ENDDO
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END

