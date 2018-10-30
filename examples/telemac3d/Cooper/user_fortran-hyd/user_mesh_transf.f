!                    ***************************
                     SUBROUTINE USER_MESH_TRANSF
!                    ***************************
!
!
!***********************************************************************
! TELEMAC3D
!***********************************************************************
!
!brief    DEFINES THE MESH TRANSFORMATION
!
!history  C.-T. PHAM (LNHE)
!+        24/03/2017
!+        V7P3
!+   Creation from not splitted CONDIM
!+   Called by CONDIM
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_TELEMAC3D
      USE INTERFACE_TELEMAC3D, EX_USER_MESH_TRANSF => USER_MESH_TRANSF
!
      IMPLICIT NONE
!
!-----------------------------------------------------------------------
!
      INTEGER IPLAN
!
!-----------------------------------------------------------------------
!
      DO IPLAN = 1,NPLAN
        TRANSF_PLANE%I(IPLAN)=3
      ENDDO
      ZSTAR%R(1)=-10.D0
      ZSTAR%R(2)=-9.D0
      ZSTAR%R(3)=-8.D0
      ZSTAR%R(4)=-7.D0
      ZSTAR%R(5)=-6.D0
      ZSTAR%R(6)=-5.D0
      ZSTAR%R(7)=-4.D0
      ZSTAR%R(8)=-3.D0
      ZSTAR%R(9)=-2.D0
      ZSTAR%R(10)=-1.D0
      ZSTAR%R(11)=0.D0
!
!-----------------------------------------------------------------------
!
      RETURN
      END
