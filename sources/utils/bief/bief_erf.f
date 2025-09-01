!> @brief Function erf (until all compilers have it).
!!        From 'Numerical Recipes' Chapter 6, and Tideway model.
!!
!! @param[in]     X OPERAND
      DOUBLE PRECISION FUNCTION BIEF_ERF
     &(X)
!
!     USE BIEF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN) :: X
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION BIEF_GAMMP
      EXTERNAL         BIEF_GAMMP
!
!-----------------------------------------------------------------------
!
      IF(X.LT.0.D0) THEN
        BIEF_ERF = -BIEF_GAMMP(0.5D0,X**2)
      ELSE
        BIEF_ERF =  BIEF_GAMMP(0.5D0,X**2)
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
