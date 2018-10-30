!                    **************************
                     SUBROUTINE USER_TOM_CORFON
!                    **************************
!
!
!***********************************************************************
! TOMAWAC
!***********************************************************************
!
!brief    USER MODIFIES THE BOTTOM TOPOGRAPHY.
!
!history  F. MARCOS
!+
!+
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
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
        IF (X(IP).GE.(1.56D0).AND.X(IP).LE.(2.78D0)) THEN
          ZF(IP)=-0.75+(30.D0/122.D0)*(X(IP)-1.56D0)
        ELSEIF (X(IP).GT.(2.78D0).AND.X(IP).LE.(5.22D0)) THEN
          ZF(IP)=-0.45D0
        ELSEIF (X(IP).GT.(5.22D0).AND.X(IP).LE.(6.44D0)) THEN
          ZF(IP)=-0.45-(30.D0/122.D0)*(X(IP)-5.22D0)
        ELSE
          ZF(IP)=-0.75D0
        ENDIF
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
