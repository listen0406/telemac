!                    *****************************
                     SUBROUTINE GAIA_CONSOLIDATION
!                    *****************************
!
!***********************************************************************
! GAIA
!***********************************************************************
!
!>@brief Handles consolidation part of gaia.
!!
!!       Only works for bed model 2 so far
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      USE INTERFACE_GAIA
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_GAIA
      USE INTERFACE_HERMES
      USE DECLARATIONS_SPECIAL
!
      USE INTERFACE_PARALLEL, ONLY : P_DMAX,P_DMIN,P_IMAX
      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IF(BED_MODEL.EQ.2) THEN
!>      @todo  Remove the keyword TASS because replaced by the type of
!!      BED_MODEL
!       BED1_UPDATE is called to update ratio_mud
        CALL BED1_UPDATE(ZR,ZF,VOLU2D)
        CALL BED_CONSOLIDATION_LAYER
      ELSEIF(BED_MODEL.EQ.3)THEN
!>      @todo Create gibson model
        WRITE(LU,*)'GIBSON IN GAIA: TO DO'
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
