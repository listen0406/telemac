!> @brief SPECIFIES AN ANALYTICAL WIND
!!        (CAN BE VARIABLE IN TIME).
!!
!! @param[in]     AT     COMPUTATION TIME
!! @param[in]     NPOIN2 NUMBER OF POINTS IN 2D
!! @param[out]    UV     WIND VELOCITY ALONG X AT THE MESH POINTS
!! @param[out]    VV     WIND VELOCITY ALONG Y AT THE MESH POINTS
!! @param[in]     VX_CTE WIND ALONG X (CONSTANT VALUE IN STEERING FILE)
!! @param[in]     VY_CTE WIND ALONG Y (CONSTANT VALUE IN STEERING FILE)
!! @param[in]     X      ABSCISSAE OF POINTS IN THE MESH
!! @param[in]     Y      ORDINATES OF POINTS IN THE MESH
      SUBROUTINE ANAVEN
!
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TOMAWAC, ONLY :  NPOIN2,
     &                                  VX_CTE, VY_CTE, UV,VV
      USE INTERFACE_TOMAWAC, EX_ANAVEN => ANAVEN
      IMPLICIT NONE
!
!     WHEN COUPLING WITH TELEMAC-2D, THIS WILL ALLOW A COPY OF WIND
!     IN TELEMAC-2D
!
!     USE METEO_TELEMAC, ONLY : WINDX,WINDY
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER  IP
!
!     STANDARD CASE (CONSTANT VALUES IN THE STEERING FILE)
!
      DO IP=1,NPOIN2
        UV(IP)=VX_CTE
        VV(IP)=VY_CTE
      ENDDO
      ! USER FORTRAN
      CALL USER_ANAVEN
!
!-----------------------------------------------------------------------
!
      RETURN
      END
