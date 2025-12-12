!> @brief USER INITIALISES VELOCITY
      SUBROUTINE USER_CONDI3D_UVW
!
      USE BIEF
      USE INTERFACE_TELEMAC3D, EX_USER_CONDI3D_UVW => USER_CONDI3D_UVW
      USE DECLARATIONS_TELEMAC3D
!
      IMPLICIT NONE
!
!-----------------------------------------------------------------------
!
      INTEGER I
!
!-----------------------------------------------------------------------
!
      DO I=1,NPOIN3
        U%R(I) = -(Y(I)-10.05D0)
        V%R(I) =  (X(I)-10.05D0)
      ENDDO

      DO I=1,NPTFR3
        UBORL%R(I)=U%R(MESH3D%NBOR%I(I))
        VBORL%R(I)=V%R(MESH3D%NBOR%I(I))
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
