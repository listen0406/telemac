!> @brief CAPS THE VALUES IN ARRAY F.
!!        MINIMUM OF F: XMIN (IF CLPMIN=.TRUE.).
!!        MAXIMUM OF F: XMAX (IF CLPMAX=.TRUE.).
!!
!! @note IF NPOIN IS NEGATIVE, WILL TREAT -NPOIN VALUES.
!!       IF NPOIN IS POSITIVE, WILL TAKE THE SIZE OF F.
!!
!! @param[in,out] F      ATTAY OF VALUES TO BE CHECKED
!! @param[in]     XMIN   MINIMUM THRESHOLD VALUE
!! @param[in]     CLPMIN LOGICAL, IF YES, CLIPPING OF MINIMUM VALUE
!! @param[in]     XMAX   MAXIMUM THRESHOLD VALUE
!! @param[in]     CLPMAX LOGICAL, IF YES, CLIPPING OF MAXIMUM VALUE
!! @param[in]     NPOIN  NUMBER OF POINTS IN THE DOMAIN
      SUBROUTINE CLIP
     &(F,XMIN,CLPMIN,XMAX,CLPMAX,NPOIN)
!
      USE BIEF, EX_CLIP => CLIP
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ)  , INTENT(INOUT) :: F
      DOUBLE PRECISION, INTENT(IN)    :: XMIN,XMAX
      LOGICAL         , INTENT(IN)    :: CLPMIN,CLPMAX
      INTEGER         , INTENT(IN)    :: NPOIN
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER NP
!
!-----------------------------------------------------------------------
!
      IF(F%TYPE.EQ.2) THEN
!       F IS A VECTOR STRUCTURE
        IF(NPOIN.LT.0) THEN
          NP = - NPOIN
        ELSE
          NP = F%DIM1
        ENDIF
        IF(CLPMIN) CALL OV('X=+(Y,C)', X=F%R, Y=F%R, C=XMIN, DIM1=NP)
        IF(CLPMAX) CALL OV('X=-(Y,C)', X=F%R, Y=F%R, C=XMAX, DIM1=NP)
      ELSE
        WRITE(LU,*) F%NAME,' IS NOT A VECTOR'
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
