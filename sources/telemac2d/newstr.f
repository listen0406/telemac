!> @brief COMPUTES THE NEW SET OF FRICTION COEFFICIENTS.
!!
!! @param[in,out] SETSTR  SET OF FRICTION COEFFICIENTS IN A BIEF_OBJ STRUCTURE
!! @param[in]     SETSTR2 OLD SET
!! @param[in]     DESC    DIRECTION OF DESCENT
!! @param[in]     RO      SETSTR=SETSTR2+RO*DESC
!! @param[in,out] RSTART  LOGICAL, RESTART COMPUTATION BECAUSE OUT OF LIMITS
!! @param[in]     NPARAM  NUMBER OF PARAMETERS TO ESTIMATE
      SUBROUTINE NEWSTR
     &(SETSTR,SETSTR2,DESC,RO,RSTART,NPARAM)
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION , INTENT(IN)    :: RO
      TYPE (BIEF_OBJ)  , INTENT(IN)    :: DESC
      TYPE (BIEF_OBJ)  , INTENT(IN)    :: SETSTR2
      TYPE (BIEF_OBJ)  , INTENT(INOUT) :: SETSTR
      LOGICAL          , INTENT(INOUT) :: RSTART
      INTEGER          , INTENT(IN)    :: NPARAM
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
!
!---------------------------------------------------------------------
!
      CALL OV('X=Y+CZ  ', X=SETSTR%R, Y=SETSTR2%R, Z=DESC%R, C=RO,
     &        DIM1=NPARAM)
!
!     TESTS LIMITS
!     LIMITS (1,100)
!
      RSTART=.FALSE.
      DO I=1,NPARAM
        IF (SETSTR%R(I).LT.1.D0) THEN
          SETSTR%R(I)=1.D0
          RSTART=.TRUE.
        ENDIF
        IF (SETSTR%R(I).GT.100.D0) THEN
          SETSTR%R(I)=100.D0
          RSTART=.TRUE.
        ENDIF
      ENDDO
!
!---------------------------------------------------------------------
!
      RETURN
      END
