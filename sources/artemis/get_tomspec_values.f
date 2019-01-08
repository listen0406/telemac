!                    *****************************
                     SUBROUTINE GET_TOMSPEC_VALUES
!                    *****************************
!
     &(CHAINTWC,SPEC)
!
!***********************************************************************
! ARTEMIS   V7P3                                     Aug 2017
!***********************************************************************
!
!brief    WRAPPER TO READ IN THE TOMAWAC ENERGY SPECTRA.
!
!history  N.DURAND (HRW)
!+        Feb 2017
!+        V7P2
!+   This is a wrapper for call to GET_TOMSPEC_VALUE1 or GET_TOMSPEC_VALUE2
!+   (eventually) depending on choice of coupling: CHAINTWC
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| CHAINTWC       |-->| COUPLING OPTION (1 OR 2 CURRENTLY ALLOWED)
!| SPEC           |<->| SPECTRUM STRUCTURE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_ARTEMIS, ONLY: SPECTRUM
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER                                 :: CHAINTWC
      TYPE(SPECTRUM)   , INTENT(INOUT)        :: SPEC
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!-----------------------------------------------------------------------
!
      SELECT CASE (CHAINTWC)
        CASE (1)
          CALL GET_TOMSPEC_VALUE1(SPEC)
        CASE (2)
          CALL GET_TOMSPEC_VALUE2(SPEC)
        CASE DEFAULT
          WRITE(LU,*) 'GET_TOMSPEC_VALUES: BAD OPTION: ',CHAINTWC
          CALL PLANTE(1)
          STOP
      END SELECT
!
!-----------------------------------------------------------------------
!
      RETURN
      END
