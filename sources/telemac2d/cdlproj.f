!> @brief PROJECTS THE SOLUTION ON THE BOUNDARY CONDITIONS.
!!
!! @param[in,out] NS     TOTAL NUMBER OF NODES
!! @param[in]     NPTFR  TOTAL NUMBER OF BOUNDARY NODES
!! @param[in]     NBOR   GLOBAL INDICES FOR BORD NODES
!! @param[in]     LIMPRO TYPES OF BOUNDARY CONDITION
!! @param[in]     XNEBOR OUTWARD UNIT NORMAL (X COMPONENT)
!! @param[in]     YNEBOR OUTWARD UNIT NORMAL (Y COMPONENT)
!! @param[in]     KNEU   CONVENTION FOR NEUMANN POINTS
!! @param[in,out] UA     WORKING TABLE
      SUBROUTINE CDLPROJ
     &(NS,NPTFR,NBOR,LIMPRO,XNEBOR,YNEBOR,KNEU,UA)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NS,NPTFR,KNEU
      INTEGER, INTENT(IN) :: NBOR(NPTFR),LIMPRO(NPTFR,6)
      DOUBLE PRECISION, INTENT(IN) :: XNEBOR(2*NPTFR),YNEBOR(2*NPTFR)
      DOUBLE PRECISION, INTENT(INOUT) :: UA(3,NS)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IS,K
!
      DOUBLE PRECISION VNX,VNY,CEN
!
!-----------------------------------------------------------------------
!
!  SLIPING CONDITION
!  ***********************
!
!
      DO K=1,NPTFR
!
        IF(LIMPRO(K,1).EQ.KNEU) THEN
!
          IS=NBOR(K)
          VNX=XNEBOR(K)
          VNY=YNEBOR(K)
          CEN=UA(2,IS)*VNX+UA(3,IS)*VNY
          UA(2,IS) = UA(2,IS) -CEN*VNX
          UA(3,IS) = UA(3,IS) -CEN*VNY
!
        ENDIF
!
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
