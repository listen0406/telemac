!                   ***************************
                    SUBROUTINE USER_MESH_TRANSF
!                   ***************************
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
!-----MESH TRANSFORMATION = 2
!      DO IPLAN = 1,NPLAN
!        TRANSF_PLANE%I(IPLAN)=2
!      ENDDO
!      ZSTAR%R(1)=0.D0
!      ZSTAR%R(2)=0.05D0
!      ZSTAR%R(3)=0.10D0
!      ZSTAR%R(4)=0.60D0
!      ZSTAR%R(5)=1.D0
!-----Fin MESH TRANSFORMATION = 2
!
!-----MESH TRANSFORMATION = 3
      DO IPLAN = 1,NPLAN
        TRANSF_PLANE%I(IPLAN)=1
      ENDDO
!            
      TRANSF_PLANE%I(20)=3
      ZPLANE%R(20)=-10.
!    
      TRANSF_PLANE%I(5)=3
      ZPLANE%R(5)=-30
!-----Fin MESH TRANSFORMATION = 3
!
!-----------------------------------------------------------------------
!
      RETURN
      END
