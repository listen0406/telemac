!> @brief USER GIVES THE PRESCRIBED DISCHARGE OF EVERY SOURCE POINT.
!!        VARIATIONS WRT TIME AND SPACE MAY BE IMPLEMENTED.
!!
!! @note T2DVEF IS THE SOURCES FILE IN TELEMAC-2D
!!
!! @param[in]     TIME   TIME
!! @param[in]     I      NUMBER OF THE SOURCE OR OF THE SOURCE REGION
!! @param[in]     DISCE  ARRAY OF DISCHARGES OF SOURCES
!!                       READ IN THE PARAMETER FILE.
!!                       NAME OF DISCE IS DSCE IN TELEMAC-2D.
!! @param[in,out] DEBSCE DISCHARGE OF SOURCE POINT
      SUBROUTINE USER_DEBSCE
     &(TIME, I, DISCE, DEBSCE)
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
!     USE DECLARATIONS_TELEMAC2D, ONLY: MAXSCE,AT,ENTET,NREJET,DT,
!    &                                  T2D_FILES,T2DVEF,OKDEBSCE
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN) :: TIME,DISCE(*)
      INTEGER         , INTENT(IN) :: I
      DOUBLE PRECISION, INTENT(INOUT) :: DEBSCE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!-----------------------------------------------------------------------
!
      RETURN
      END
