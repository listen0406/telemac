!> @brief DEALLOCATES MEMORY FOR A SPECTRAL DATA STRUCTURE : SPEC.
!!
!! @param[in,out] SPEC STRUCTURE TO BE DEALLOCATED
!! @param[out]    NSPE NUMBER OF TOMAWAC SPECTRA IN FILE
      SUBROUTINE BIEF_DEALLSPEC
     &(SPEC,NSPE)
!
      USE BIEF_DEF
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(SPECTRUM)   , INTENT(INOUT)        :: SPEC
      INTEGER NSPE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DO I=1,NSPE
        DEALLOCATE(SPEC%ADR(I)%SOUTER)
        NULLIFY(SPEC%ADR(I)%SOUTER)
      ENDDO
      DEALLOCATE(SPEC%ADR)
      NULLIFY(SPEC%ADR)
!
!-----------------------------------------------------------------------
!
      DEALLOCATE(SPEC%NOUTER)
      NULLIFY(SPEC%NOUTER)
      DEALLOCATE(SPEC%XOUTER)
      NULLIFY(SPEC%XOUTER)
      DEALLOCATE(SPEC%YOUTER)
      NULLIFY(SPEC%YOUTER)
!
!-----------------------------------------------------------------------
!
      DEALLOCATE(SPEC%DIR)
      NULLIFY(SPEC%DIR)
      DEALLOCATE(SPEC%FRE)
      NULLIFY(SPEC%FRE)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
