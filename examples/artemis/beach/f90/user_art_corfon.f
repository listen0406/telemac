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
      DO I = 1,NPOIN
        ZF%R(I) = -15.D0 + 50.D0*(2.5D3-MESH%Y%R(I))/2.5D3
        IF (ZF%R(I).LE.0.1D0) ZF%R(I) = 0.1D0
        ZF%R(I)=-ZF%R(I)
      ENDDO
!
!-----------------------------------------------------------------------
!
!-----------------------------------------------------------------------
!
      RETURN
      END
