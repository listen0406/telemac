!                       ***********************
                        SUBROUTINE YASMI_KHIONE
!                       ***********************
     &  (YASMI)
!
!
!***********************************************************************
! TELEMAC2D   V8P1
!***********************************************************************
!
!brieF tells which tracers will have implicit source terms
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| YASMI          |<--| LOGICS FOR IMPLICIT SOURCE TERMS
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_KHIONE, ONLY : THERMAL_BUDGET, EXPLICIT_TGM, 
     & NC_FRA, IND_FRA, IND_T
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
      LOGICAL, INTENT(INOUT)::  YASMI(*)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: K, J
!
!-----------------------------------------------------------------------
!
      IF(THERMAL_BUDGET) THEN
        IF(EXPLICIT_TGM.EQV..FALSE.) THEN
          YASMI(IND_T) = .TRUE.
          DO K=1,NC_FRA
            J = IND_FRA+K-1
            YASMI(J) = .TRUE.
          ENDDO
        ENDIF
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
