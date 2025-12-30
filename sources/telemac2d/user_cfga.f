!                   **********************
                    SUBROUTINE USER_CFGA
!                   **********************
     &(CFGA)
!
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!brief    MODIFIES THE GAIA FRICTION COEFFICIENT.
!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC2D
!      USE INTERFACE_TELEMAC2D, EX_USER_CFGA => USER_CFGA
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ),    INTENT(INOUT):: CFGA
      DOUBLE PRECISION            :: TIERS
      INTEGER                     :: I
!
!-----------------------------------------------------------------------
!
      RETURN
      END
