!> @brief DEFINES THE MESH TRANSFORMATION
      SUBROUTINE USER_MESH_TRANSF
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
      DO IPLAN=1,NPLAN
        TRANSF_PLANE%I(IPLAN)=1
      ENDDO
      TRANSF_PLANE%I(4)=3
      ZPLANE%R(4)=-0.2D0
!
!-----------------------------------------------------------------------
!
      RETURN
      END
