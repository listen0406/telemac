!> @brief COMPUTES THE FRICTION VELOCITY U*
!!        FOR ALL THE NODES IN THE 2D MESH.
!!
!! @note USES A DRAG COEFFICIENT WHICH VARIES LINEARLY WITH
!!       WIND SPEED. THE FORMULATION IS IDENTICAL TO THAT
!!       USED IN WAM-CYCLE 3 (WAMDI GROUP, 1988).
!!
!! @par Reference
!! WAMDI GROUP (1988) :
!! "A THIRD GENERATION OCEAN WAVE PREDICTION MODEL".
!! JPO, VOL 18, PP 1775-1810.
!!
!! @param[in,out] USTAR  FRICTION VELOCITY
!! @param[in]     NPOIN2 NUMBER OF POINTS IN 2D MESH
      SUBROUTINE USTAR2
     &( USTAR, NPOIN2)
!
      USE DECLARATIONS_TOMAWAC, ONLY : UV, VV
      USE INTERFACE_TOMAWAC, EX_USTAR2 => USTAR2
      IMPLICIT NONE
!
!.....VARIABLES IN ARGUMENT
!     """"""""""""""""""""
      INTEGER, INTENT(IN)    ::  NPOIN2
      DOUBLE PRECISION, INTENT(INOUT) :: USTAR(NPOIN2)
!
!.....LOCAL VARIABLES
!     """""""""""""""""
      INTEGER  IP
      DOUBLE PRECISION UVENT , CDRAG
!
!
!.....MAIN LOOP ON THE NODES OF THE 2D MESH
!     """""""""""""""""""""""""""""""""""""""""""""""""""""
      DO IP=1,NPOIN2
!
!.......COMPUTES THE WIND SPEED 10 METERS ABOVE WATER
!       """""""""""""""""""""""""""""""""""""""""
        UVENT=SQRT(UV(IP)**2+VV(IP)**2)
!
!.......COMPUTES THE DRAG COEFFICIENT
!       """""""""""""""""""""""""""""""""
        CDRAG = 6.5D-5*UVENT + 8.D-4
        IF (UVENT.LT.7.5D0) CDRAG = 1.2875D-3
!
!.......COMPUTES THE FRICTION VELOCITY
!       """""""""""""""""""""""""""""""""""
        USTAR(IP)=SQRT(CDRAG)*UVENT
!
      ENDDO ! IP
!
      RETURN
      END
