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
!     USE DECLARATIONS_TELEMAC2D, ONLY: AT,ENTET,NTRAC,TSCE,NREJET,
!    &                                  T2D_FILES,T2DVEF,OKTRSCE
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
!
!-----------------------------------------------------------------------
!
      RETURN
      END
