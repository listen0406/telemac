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
!       NORTHERNMOST SOLID BOUNDARIES
!
        IF(JB.GE.59 .AND. JB.LE.140) THEN
            LIHBOR%I(I) = KLOG
            TETAP%R(I) = DABS(40.D0 - TETAB%R(I))
            IF(DCOS(TETAP%R(I)).LT.0.D0) THEN
              TETAP%R(I) = DACOS(-DCOS(TETAP%R(I)))
            ENDIF
        ENDIF
!
        IF(JB.GE.141 .AND. JB.LE.196) THEN
            LIHBOR%I(I) = KLOG
            TETAP%R(I) = DABS(102.D0 - TETAB%R(I))
            IF(DCOS(TETAP%R(I)).LT.0.D0) THEN
              TETAP%R(I) = DACOS(-DCOS(TETAP%R(I)))
            ENDIF
        ENDIF
!
!       SOUTHERNMOST INCIDENT BOUNDARIES - ALREADY DEFINED AS SUCH IN CLI
!
!
      ENDDO !I=1,NPTFR
!
!-----------------------------------------------------------------------
!
      RETURN
      END
