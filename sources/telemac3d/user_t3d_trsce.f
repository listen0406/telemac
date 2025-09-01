!> @brief PRESCRIBES THE TRACER AT THE SOURCES
!!        (CAN BE A FUNCTION OF TIME).
!!
!! @param[in,out] T3D_TRSCE
!! @param[in]     TIME      TIME
!! @param[in]     I         SOURCE RANK
!! @param[in]     ITRAC     TRACER RANK
      SUBROUTINE USER_T3D_TRSCE
     &( T3D_TRSCE, TIME , I , ITRAC )
!
      USE DECLARATIONS_SPECIAL
      USE BIEF
      USE DECLARATIONS_TELEMAC3D
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(INOUT) :: T3D_TRSCE
      DOUBLE PRECISION, INTENT(IN) :: TIME
      INTEGER         , INTENT(IN) :: I,ITRAC
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!-----------------------------------------------------------------------
!
!
!-----------------------------------------------------------------------
!
      RETURN
      END
