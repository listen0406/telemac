!> @brief USER SPECIFIES AN ANALYTICAL WIND
!!        (CAN BE VARIABLE IN TIME).
!!
!! @param[in]     AT     COMPUTATION TIME
!! @param[in]     DDC    DATE OF COMPUTATION BEGINNING
!! @param[in]     NPOIN2 NUMBER OF POINTS IN 2D
!! @param[out]    UV     WIND VELOCITY ALONG X AT THE MESH POINTS
!! @param[out]    VV     WIND VELOCITY ALONG Y AT THE MESH POINTS
!! @param[in]     VX_CTE WIND ALONG X (CONSTANT VALUE IN STEERING FILE)
!! @param[in]     VY_CTE WIND ALONG Y (CONSTANT VALUE IN STEERING FILE)
!! @param[in]     X      ABSCISSAE OF POINTS IN THE MESH
!! @param[in]     Y      ORDINATES OF POINTS IN THE MESH
      SUBROUTINE USER_ANAVEN
!
      USE DECLARATIONS_SPECIAL
!     USE DECLARATIONS_TOMAWAC, ONLY :  NPOIN2, AT    , DDC   ,
!    &                                  VX_CTE, VY_CTE, X, Y,UV,VV
!     USE METEO_TELEMAC, ONLY : WINDX,WINDY
      USE INTERFACE_TOMAWAC, EX_USER_ANAVEN => USER_ANAVEN
      IMPLICIT NONE

!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!-----------------------------------------------------------------------
!
!     EXAMPLE IF COUPLING WITH TELEMAC-2D
!     READING TOMAWAC WIND IN TELEMAC-2D SHOULD BE POSSIBLE ALSO
!
!     DO IP=1,NPOIN2
!       UV(IP)=WINDX%R(IP)
!       VV(IP)=WINDY%R(IP)
!     ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
