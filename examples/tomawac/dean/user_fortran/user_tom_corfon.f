!> @brief USER MODIFIES THE BOTTOM TOPOGRAPHY.
      SUBROUTINE USER_TOM_CORFON
!
      USE BIEF
      USE DECLARATIONS_TOMAWAC
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_TOMAWAC, EX_USER_TOM_CORFON => USER_TOM_CORFON
      IMPLICIT NONE
!
!-----------------------------------------------------------------------
!
      INTEGER IP
!
!-----------------------------------------------------------------------
!
      DO IP=1,NPOIN2
        ZF(IP) = - 0.25D0*(300.D0 - X(IP))**(2./3.)
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
