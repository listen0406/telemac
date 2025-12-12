!> @brief MODIFIES THE BOTTOM TOPOGRAPHY.
      SUBROUTINE USER_ART_CORFON
!
      USE BIEF
      USE DECLARATIONS_ARTEMIS
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
      INTEGER I
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
! set minimum depths

      DO I = 1,NPOIN
        IF ((COTINI-ZF%R(I)).LT.1.D0) ZF%R(I) = COTINI-1.D0
      ENDDO
!
!-----------------------------------------------------------------------
!
!-----------------------------------------------------------------------
!
      RETURN
      END
