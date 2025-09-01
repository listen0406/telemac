!> @brief SETS THE CONSTANTS FOR THE K-EPSILON MODEL.
!!
!! @param[out]    KARMAN VON KARMAN CONSTANT
!! @param[out]    CMU    CONSTANT IN K-EPSILON MODEL
!! @param[out]    C1     CONSTANT IN K-EPSILON MODEL
!! @param[out]    C2     CONSTANT IN K-EPSILON MODEL
!! @param[out]    SIGMAK K-EPSILON CONSTANT FOR DIFFUSION OF K
!! @param[out]    SIGMAE K-EPSILON CONSTANT FOR DIFFUSION OF EPSILON
!! @param[out]    ESTAR  CONSTANT IN K-EPSILON MODEL
!! @param[out]    SCHMIT SCHMITT NUMBER
!! @param[out]    KMIN   MINIMUM K IF CLIPPING
!! @param[out]    KMAX   MAXIMUM K IF CLIPPING
!! @param[out]    EMIN   MINIMUM EPSILON IF CLIPPING
!! @param[out]    EMAX   MAXIMUM EPSILON IF CLIPPING
      SUBROUTINE COSAKE
     &(KARMAN,CMU,C1,C2,SIGMAK,SIGMAE,ESTAR,SCHMIT,KMIN,KMAX,EMIN,EMAX)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(OUT) :: KMIN,KMAX,EMIN,EMAX
      DOUBLE PRECISION, INTENT(OUT) :: KARMAN,CMU,C1,C2
      DOUBLE PRECISION, INTENT(OUT) :: SIGMAK,SIGMAE,ESTAR,SCHMIT
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
! KARMAN CONSTANT
!
!     UP TO VERSION 6.0 : 0.41, FROM VERSION 6.1 ON : 0.40
      KARMAN = 0.40D0
      CMU    = 0.09D0
      C1     = 1.44D0
      C2     = 1.92D0
      SIGMAK = 1.00D0
      SIGMAE = 1.30D0
      ESTAR  = 0.15D0
!
! SCHMIDT NUMBER
!
      SCHMIT = 0.50D0
!
! RANGE OF VALUES USED TO CLIP K AND EPSILON
!
      KMIN = 1.D-8
      EMIN = 1.D-8
      KMAX = 1.D10
      EMAX = 1.D10
!
!-----------------------------------------------------------------------
!
      RETURN
      END
