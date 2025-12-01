!> @brief GIVES 0 IF (ABS(X)<EPS) AND 1 ELSWHERE
!!
!! @param[in]     X   INPUT VARIABLE
!! @param[in]     EPS TOLERENCE
      DOUBLE PRECISION FUNCTION ANTI_DIRAC
     &( X,EPS )
!
      USE BIEF, EX_ANTI_DIRAC => ANTI_DIRAC
      USE DECLARATIONS_SPECIAL
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN) :: X,EPS
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IF(ABS(X).LT.EPS) THEN
        ANTI_DIRAC=0.D0
      ELSE
        ANTI_DIRAC=1.0D0
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
