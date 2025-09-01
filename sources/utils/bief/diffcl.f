!> @brief INITIALISES THE VALUE OF THE TRACER FOR BOUNDARY
!!        CONDITIONS OF TYPE DIRICHLET, IN THE DIFFUSION STEP.
!!
!! @param[in]     LITBOR TYPES OF BOUNDARY CONDITIONS FOR THE TRACER
!! @param[in]     TTILD  TRACER AFTER ADVECTION
!! @param[in,out] TBOR   PRESCRIBED BOUNDARY CONDITIONS ON T.
!! @param[in]     NBOR   GLOBAL NUMBERS OF BOUNDARY POINTS
!! @param[in]     ICONV  THE CONVENTION FOR THE ADVECTION SCHEME
!!                       E.G. 1 FOR CHARACTERISTICS
!! @param[in]     NPOIN  NUMBER OF POINTS
!! @param[in]     NPTFR  NUMBER OF BOUNDARY POINTS
      SUBROUTINE DIFFCL
     &(LITBOR,TTILD,TBOR,NBOR,ICONV,NPOIN,NPTFR)
!
      USE DECLARATIONS_TELEMAC
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NPOIN,NPTFR,ICONV
      INTEGER, INTENT(IN)             :: NBOR(NPTFR)
      INTEGER, INTENT(IN)             :: LITBOR(NPTFR)
      DOUBLE PRECISION, INTENT(IN)    :: TTILD(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: TBOR(NPTFR)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER K
!
!----------------------------------------------------------------------
!
!  INITIALISES TBOR (SEE CONSTRUCTION OF LIMTRA IN DIFFIN)
!
      IF(ICONV.EQ.ADV_CAR) THEN
!
      DO K=1,NPTFR
!
!  IMPOSES THE RESULT OF ADVECTION AT FREE EXITS
!                      WITH THE METHOD OF CHARACTERISTICS
!
        IF(LITBOR(K).EQ.KSORT) TBOR(K) = TTILD(NBOR(K))
!
      ENDDO ! K
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
