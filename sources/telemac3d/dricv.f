!> @brief COMPUTES THE DAMPING FUNCTION ACCORDING TO THE
!!        RICHARDSON NUMBER FOR VISCOSITIES OBTAINED USING
!!        A MIXING LENGTH MODEL.
!!        HERE MUNK AND ANDERSON MODEL.
!!
!! @par Reference
!! JOURNAL OF MARINE RESEARCH VOLUME 1  1948.
!!
!! @param[in,out] FRI    DAMPING FUNCTION FOR VELOCITIES
!! @param[in,out] FRT    DAMPING FUNCTION FOR TRACERS
!! @param[in]     RI     RICHARDSON NUMBER
!! @param[in]     NPOIN3 NUMBER OF 3D POINTS
      SUBROUTINE DRICV
     & (FRI,FRT,RI,NPOIN3)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NPOIN3
      DOUBLE PRECISION, INTENT(INOUT) :: FRI(NPOIN3),FRT(NPOIN3)
      DOUBLE PRECISION, INTENT(IN)    :: RI(NPOIN3)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
      DOUBLE PRECISION A,B,EPS
!
!-----------------------------------------------------------------------
!
! DAMPING FUNCTION FOR VELOCITIES: (1+A*RI)**B
!
      A=10.D0
      B=-0.5D0
      EPS=1.D-8
!
      DO I=1,NPOIN3
        IF(RI(I).GT.EPS) THEN
          FRI(I)=(1.D0+A*RI(I))**B
        ELSE
          FRI(I)=1.D0
        ENDIF
      ENDDO
!
!-----------------------------------------------------------------------
!
! DAMPING FUNCTION FOR TRACERS: (1+A*RI)**B
!
      A=3.33D0
      B=-1.5D0
      EPS=1.D-8
!
      DO I=1,NPOIN3
        IF(RI(I).GT.EPS) THEN
          FRT(I)=(1.D0+A*RI(I))**B
        ELSE
          FRT(I)=1.D0
        ENDIF
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
