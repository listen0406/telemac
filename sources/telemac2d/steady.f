!> @brief CHECKS IF A STEADY STATE IS REACHED.
!!
!! @warning ARRET IS NOT INITIALISED
!!
!! @param[in]     H1     DEPTH TO BE COMPARED WITH H2
!! @param[in]     H2     DEPTH TO BE COMPARED WITH H1
!! @param[in]     NPH    NUMBER OF POINTS FOR DEPTH
!! @param[in]     U1     VELOCITY U TO BE COMPARED WITH U2
!! @param[in]     U2     VELOCITY U TO BE COMPARED WITH U1
!! @param[in]     NPU    NUMBER OF POINTS FOR VELOCITY U
!! @param[in]     V1     VELOCITY V TO BE COMPARED WITH V2
!! @param[in]     V2     VELOCITY V TO BE COMPARED WITH V1
!! @param[in]     NPV    NUMBER OF POINTS FOR VELOCITY V
!! @param[in]     NTRAC  NUMBER OF TRACERS
!! @param[in]     T1     TRACERS TO BE COMPARED WITH T2
!! @param[in]     T2     TRACERS TO BE COMPARED WITH T1
!! @param[in]     NPT    NUMBER OF POINTS FOR TRACERS
!! @param[in]     CRIPER STOP CRITERIA IN FOLLOWING ORDER:
!!                       H , U , V , T
!! @param[in,out] ARRET  .TRUE. IF STEADY STATE REACHED
      SUBROUTINE STEADY
     &(H1,H2,NPH,U1,U2,NPU,V1,V2,NPV,NTRAC,T1,T2,NPT,CRIPER,ARRET)
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)          :: NPH,NPU,NPV,NPT,NTRAC
      LOGICAL, INTENT(INOUT)       :: ARRET
      DOUBLE PRECISION, INTENT(IN) :: H1(NPH),H2(NPH),U1(NPU),U2(NPU)
      DOUBLE PRECISION, INTENT(IN) :: V1(NPV),V2(NPV)
      DOUBLE PRECISION, INTENT(IN) :: CRIPER(3)
      TYPE(BIEF_OBJ)  , INTENT(IN) :: T1,T2
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,ITRAC
!
!-----------------------------------------------------------------------
!
!     CHECKS THE WATER DEPTH
!
      DO I = 1 , NPH
        IF(ABS(H1(I)-H2(I)).GT.CRIPER(1)) GO TO 1000
      ENDDO
!
!-----------------------------------------------------------------------
!
!     CHECKS U
!
      DO I = 1 , NPU
        IF(ABS(U1(I)-U2(I)).GT.CRIPER(2)) GO TO 1000
      ENDDO
!
!-----------------------------------------------------------------------
!
!     CHECKS V
!
      DO I = 1 , NPV
        IF(ABS(V1(I)-V2(I)).GT.CRIPER(2)) GO TO 1000
      ENDDO
!
!-----------------------------------------------------------------------
!
!  CHECKS THE TRACER
!
      IF(NTRAC.GT.0) THEN
!
      DO ITRAC=1,NTRAC
        DO I = 1 , NPT
          IF(ABS(T1%ADR(ITRAC)%P%R(I)
     &          -T2%ADR(ITRAC)%P%R(I)).GT.CRIPER(3)) GO TO 1000
        ENDDO
      ENDDO
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      ARRET=.TRUE.
!
!-----------------------------------------------------------------------
!
1000  CONTINUE
!
!-----------------------------------------------------------------------
!
      RETURN
      END
