!> @brief Memory allocation of structures, aliases, blocks...
      SUBROUTINE DEALL_WAQTEL
!
      USE BIEF
      USE DECLARATIONS_WAQTEL
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!

!
!-----------------------------------------------------------------------
!
!     DEGRADATION LAW
!
      CALL BIEF_DEALLOBJ(K2)
      CALL BIEF_DEALLOBJ(RAYEFF)
      CALL BIEF_DEALLOBJ(RAYAED2)

      IF(ALLOCATED(LOITRAC)) THEN
        DEALLOCATE(LOITRAC)
        DEALLOCATE(COEF1TRAC)
      ENDIF
!
!-----------------------------------------------------------------------
!
!     MICROPOL
!
      IF(7*INT(WAQPROCESS/7).EQ.WAQPROCESS) THEN
        CALL BIEF_DEALLOBJ(RS)
        CALL BIEF_DEALLOBJ(BTABOF)
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE DEALL_WAQTEL
