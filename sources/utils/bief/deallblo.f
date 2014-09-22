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
      INTEGER I, J, NLEN
      LOGICAL INVEC
!
!-----------------------------------------------------------------------
!
      ! If the block contains nothing ... do nothing
      IF(BLO%N.GT.0) THEN
        WRITE(*,*) 'debug:', BLO%NAME, BLO%N
        DO I=1,BLO%N
            ! If the element of the block was added using bief_all_in_vec 
            ! This means we have to deallocate the vector and the pointer
            IF(BLO%ADR(I)%P%TYPDIA(1:1).EQ.'W') THEN
              WRITE(*,*) '--debug:', 'name ',BLO%ADR(I)%P%NAME
              WRITE(*,*) '--debug:', 'i ',i
              WRITE(*,*) '--debug:', 'invec ',BLO%ADR(I)%P%TYPDIA(1:1)
              WRITE(*,*) '--debug:', 'type ',ASSOCIATED(BLO%ADR(I)%P)
              CALL BIEF_DEALLVEC(BLO%ADR(I)%P)
              BLO%ADR(I)%P%TYPDIA = ' '
              DEALLOCATE(BLO%ADR(I)%P)
            ELSE
              WRITE(*,*) '--debug:', 'name ',BLO%ADR(I)%P%NAME
              WRITE(*,*) '--debug:', 'i ',i
              WRITE(*,*) '--debug:', 'invec ',BLO%ADR(I)%P%TYPDIA(1:1)
              WRITE(*,*) '--debug:', 'type ',ASSOCIATED(BLO%ADR(I)%P)
            ENDIF
          NULLIFY(BLO%ADR(I)%P)
        ENDDO
        DEALLOCATE(BLO%ADR)
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
