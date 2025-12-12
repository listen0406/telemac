!> @brief DEFINES ZONES IN THE MESH. THE RESULT MUST BE :
!!        NZONE : THE NUMBER OF ZONES,
!!        ZONE : STRUCTURE OF SIZE NPOIN STATING THE ZONE NUMBER
!!        OF EVERY POINT.
      SUBROUTINE USER_DEF_ZONES
!
      USE BIEF
      USE DECLARATIONS_TELEMAC2D
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
!
!-----------------------------------------------------------------------
!
      NZONE = 1
!
      DO I=1,NPOIN
        ZONE%I(I) = 1
      ENDDO
!-----------------------------------------------------------------------
!
      RETURN
      END

