!> @brief ENSURES THE CONDITION U . N = 0  (U AND N ARE VECTORS).
!!        (FOR A LATERAL SOLID BOUNDARY, DUPLICATES THE NORMAL
!!        COMPONENT OF THE VELOCITY, COMPUTED BY TELEMAC, ON THE VERTICAL).
!!        ALSO ENSURES THE DIRICHLET CONDITIONS.
!!
!! @param[in]     LIHBOR TYPE OF BOUNDARY CONDITIONS ON DEPTH
!! @param[in,out] U
!! @param[in,out] V
!! @param[in]     XNEBOR X COMPONENT OF NORMAL VECTOR FOR BOUNDARY POINTS
!! @param[in]     YNEBOR Y COMPONENT OF NORMAL VECTOR FOR BOUNDARY POINTS
!! @param[in]     NBOR   GLOBAL NUMBER OF BOUNDARY POINTS
!! @param[in]     NPTFR  NUMBER OF BOUNDARY POINTS IN 2D
!! @param[in,out] NPLAN  NUMBER OF PLANES IN THE 3D MESH OF PRISMS
!! @param[in]     NPOIN2 NUMBER OF POINTS IN 2D
!! @param[in]     KLOG   CONVENTION FOR SOLID BOUNDARY
      SUBROUTINE AIRWIK3
     & (LIHBOR,U,V,XNEBOR,YNEBOR,NBOR,NPTFR,NPLAN,NPOIN2,KLOG)
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!----------------------------------------------------------------------
!
      INTEGER, INTENT(IN) :: NPTFR,NPLAN,NPOIN2,KLOG
      INTEGER, INTENT(IN) :: LIHBOR(NPTFR),NBOR(NPTFR)
!
      DOUBLE PRECISION, INTENT(IN)    :: XNEBOR(NPTFR),YNEBOR(NPTFR)
      DOUBLE PRECISION, INTENT(INOUT) :: U(NPOIN2,NPLAN),V(NPOIN2,NPLAN)
!
!-----------------------------------------------------------------------
!
      INTEGER IPTFR,IPLAN,IPOIN
      DOUBLE PRECISION PSCAL
!
!***********************************************************************
!
! BOUNDARY CONDITIONS
!
! ENFORCES BC'S ON THE 3D FIELDS
!
      DO IPLAN=1,NPLAN
        DO IPTFR=1,NPTFR
          IF(LIHBOR(IPTFR).EQ.KLOG) THEN
            IPOIN=NBOR(IPTFR)
            PSCAL = U(IPOIN,IPLAN)*XNEBOR(IPTFR)
     &            + V(IPOIN,IPLAN)*YNEBOR(IPTFR)
            U(IPOIN,IPLAN) = U(IPOIN,IPLAN) - PSCAL*XNEBOR(IPTFR)
            V(IPOIN,IPLAN) = V(IPOIN,IPLAN) - PSCAL*YNEBOR(IPTFR)
          ENDIF
        ENDDO
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
