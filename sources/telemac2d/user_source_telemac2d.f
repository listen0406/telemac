!> @brief REDEFINES THE CHARACTERISTICS OF THE SOURCES
!!        WITHOUT USING THE STEERING FILE.
!!
!! @verbatim
!!     EXAMPLE
!!     NREJET = ?  (UNTIL MAXSCE)
!!     NREJEU = NREJET (IF VELOCITIES GIVEN)
!!     DO I=1,NREJET
!!       XSCE(I) = ???
!!       YSCE(I) = ???
!!       DSCE(I) = ???
!!       TSCE(I) = ???
!!       USCE(I) = ???
!!       VSCE(I) = ???
!!     ENDDO
!! @endverbatim
      SUBROUTINE USER_SOURCE_TELEMAC2D
!
      USE BIEF
      USE DECLARATIONS_TELEMAC2D
!
      IMPLICIT NONE
!
      INTEGER I,J
!
!-----------------------------------------------------------------------
!
      IF (.FALSE.) THEN
!     EXAMPLE
      NREJET = 1 ! (UNTIL MAXSCE)
      NREJEU = NREJET ! (IF VELOCITIES GIVEN)

      DO I=1,NREJET

        XSCE(I) = 0.D0
        YSCE(I) = 0.D0
        DSCE(I) = 0.D0
        USCE(I) = 0.D0
        VSCE(I) = 0.D0
        DO J=1,NTRAC
          TSCE(I,J) = 0.D0
        ENDDO

      ENDDO
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
