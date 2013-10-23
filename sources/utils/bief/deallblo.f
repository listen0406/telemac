!                    *****************
                     SUBROUTINE DEALLBLO
!                    *****************
!
     &( BLO )
!
!***********************************************************************
! BIEF   V6P3                                   21/08/2010
!***********************************************************************
!
!brief    DEALLOCATES MEMORY FOR A BLOCK STRUCTURE.
!
!history  Y AUDOUIN (LNHE)
!+        10/01/95
!+        V5P5
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| BLO            |-->| THE BLOCK TO BE ALLOCATED
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
!
      IMPLICIT NONE
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ)  , INTENT(INOUT) :: BLO
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
!
!-----------------------------------------------------------------------
!
      ! If the block contains nothing ... do nothing
      IF(BLO%N.GT.1) THEN
        DO I=1,BLO%N
          IF(ASSOCIATED(BLO%ADR(I)%P)) THEN
            ! Solution not used because of the scan we cannot call bief_dellobj (recursion)
            ! CALL BIEF_DEALLOBJ(BLO%ADR(I)%P)
            ! VECTOR
            IF(BLO%ADR(I)%P%TYPE.EQ.2) THEN
              CALL BIEF_DEALLVEC(BLO%ADR(I)%P)
            ! MATRICE
            ELSEIF(BLO%ADR(I)%P%TYPE.EQ.3) THEN
              CALL BIEF_DEALLMAT(BLO%ADR(I)%P)
            ENDIF
            
          ENDIF
        ENDDO
        DEALLOCATE(BLO%ADR)
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
