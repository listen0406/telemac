!> @brief ASSEMBLES HORIZONTAL EDGE BY EDGE FLUXES ON POINTS.
!!
!! @param[in]     FLOW   FLUXES (SIZE OF FLOW MAY NOT EXCEED
!!                       NSEG2D*NPLAN, THOUGH THE TOTAL NUMBER OF
!!                       SEGMENTS IS LARGER)
!! @param[in,out] F      F WHERE THE FLUXES ARE ASSEMBLED
!! @param[in]     NPOIN3 NUMBER OF POINTS
!! @param[in]     NPLAN  NUMBER OF PLANES
!! @param[in]     NSEG2D NUMBER OF SEGMENTS IN 2D
!! @param[in]     GLOSEG GLOBAL NUMBER OF THE 2 POINTS OF A SEGMENT
!! @param[in]     SIZGLO FIRST DIMENSION OF GLOSEG
!! @param[in]     INIFLO IF(YES) F WILL BE INITIALISED AT 0
      SUBROUTINE ASSEG_3D
     &(FLOW,F,NPOIN3,NPLAN,NSEG2D,GLOSEG,SIZGLO,INIFLO)
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!!++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
!
      INTEGER, INTENT(IN)             :: NSEG2D,NPOIN3,SIZGLO,NPLAN
      INTEGER, INTENT(IN)             :: GLOSEG(SIZGLO,2)
      DOUBLE PRECISION, INTENT(IN)    :: FLOW(*)
!                                        HERE * = NESG2D*NPLAN
      DOUBLE PRECISION, INTENT(INOUT) :: F(NPOIN3)
      LOGICAL, INTENT(IN)             :: INIFLO
!
!!++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
!
      INTEGER ISEG,I
!
!-----------------------------------------------------------------------
!
!     INITIALISES THE FLOW TO 0.D0
!
      IF(INIFLO) THEN
        DO I = 1,NPOIN3
          F(I) = 0.D0
        ENDDO
      ENDIF
!
!-----------------------------------------------------------------------
!
!     ASSEMBLES THE FLUXES OF HORIZONTAL SEGMENTS
!
      DO ISEG = 1,NSEG2D*NPLAN
        F(GLOSEG(ISEG,1))=F(GLOSEG(ISEG,1))+FLOW(ISEG)
        F(GLOSEG(ISEG,2))=F(GLOSEG(ISEG,2))-FLOW(ISEG)
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
