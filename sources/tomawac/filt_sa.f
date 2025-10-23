!> @brief NUMERICAL FILTER TO SMOOTH THE WAVE AMPLITUDES OF
!!        DIRECTIONAL SPECTRA
      SUBROUTINE FILT_SA
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TOMAWAC
!
      USE INTERFACE_TOMAWAC, EX_FILT_SA => FILT_SA
      IMPLICIT NONE
!
      LISFON =1
!
      CALL FILTER(SA,.TRUE.,ST1,ST2,AM1,'MATMAS          ',
     &            1.D0,ST1,ST1,ST1,ST1,ST1,ST1,MESH,.FALSE.,ST1,LISFON)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
