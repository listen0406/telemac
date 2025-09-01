!> @brief WRAPPER TO READ IN THE TOMAWAC ENERGY SPECTRA.
!!
!! @param[in]     CHAINTWC NESTING OPTION (1 OR 2 CURRENTLY ALLOWED)
!! @param[in,out] SPEC     SPECTRUM STRUCTURE
      SUBROUTINE GET_TOMSPEC_VALUES
     &(CHAINTWC,SPEC)
!
      USE BIEF_DEF, ONLY: SPECTRUM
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
