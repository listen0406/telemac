!> @brief TAKES INTO ACCOUNT USER-SPECIFIED BOUNDARY CONDITIONS.
!!        THEY ARE GIVEN BY SEGMENT.
      SUBROUTINE USER_BORH
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_ARTEMIS
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
      INTEGER I,JB
!
      INTRINSIC DCOS,DABS,DACOS
!
!-----------------------------------------------------------------------
!
! ALL ANGLES ARE IN  DEGREES
!                    -------
! ---------------------------------------
!
      DO I=1,NPTFR
        JB=BOUNDARY_COLOUR%I(I)
!
!       SOLID BOUNDARIES
!       - TETAP%R(I) = 0.D0 (DEFAULT)
!       - ALFAP%R(I) = 0.D0 (DEFAULT)
!       - RP VALUES READ IN THE CONLIM FILE
!
!
!       OPEN BOUNDARIES
!
        IF(JB.GE.132 .AND. JB.LE.164) THEN
          TETAP%R(I) = DABS( 10.D0 - TETAB%R(I) )
          IF(DCOS(TETAP%R(I)).LT.0.D0) THEN
            TETAP%R(I) = DACOS(-DCOS(TETAP%R(I)))
          ENDIF
        ELSEIF(JB.GE.165 .AND. JB.LE.252) THEN
          TETAP%R(I) = DABS( 45.D0 - TETAB%R(I) )
          IF(DCOS(TETAP%R(I)).LT.0.D0) THEN
            TETAP%R(I) = DACOS(-DCOS(TETAP%R(I)))
          ENDIF
        ENDIF
!
!       INCIDENT BOUNDARIES
!       - HB AND TETAB DEFINED OUTSIDE BORH IN READ_BIN_FRLIQ
!       AND ARTEMIS RESPECTIVELY
!       - TETAP%R(I) = 0.D0 (DEFAULT)
!
      ENDDO !I=1,NPTFR
!
!-----------------------------------------------------------------------
!
      RETURN
      END
