!> @brief USER PRESCRIBES THE TRACER VALUES AT THE SOURCES.
!!        THIS VALUE MAY VARY IN TIME.
!!
!! @param[in]     TIME  TIME
!! @param[in]     I     SOURCE RANK
!! @param[in]     ITRAC TRACER RANK
!! @param[in,out] TRSCE TRACER AT THE SOURCE
      SUBROUTINE USER_TRSCE
     &(TIME, I, ITRAC, TRSCE)
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC2D, ONLY: TSCE
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN) :: TIME
      INTEGER         , INTENT(IN) :: I,ITRAC
      DOUBLE PRECISION, INTENT(INOUT) :: TRSCE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IF(TIME.GE.1800.D0.AND.TIME.LE.3600.D0) THEN
        TRSCE = TSCE(I,ITRAC)
      ELSEIF(TIME.GE.4800.D0.AND.TIME.LE.7200.D0) THEN
        TRSCE = TSCE(I,ITRAC)
      ELSE
        TRSCE = 0.D0
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
