!> @brief SPECIFIES A ! STATIONARY ! ANALYTICAL CURRENT.
!!
!! @param[in]     NPOIN2 NUMBER OF POINTS IN 2D
!! @param[out]    UC     CURRENT VELOCITY ALONG X AT THE MESH POINTS
!! @param[out]    VC     CURRENT VELOCITY ALONG Y AT THE MESH POINTS
!! @param[in]     X      ABSCISSAE OF POINTS IN THE MESH
!! @param[in]     Y      ORDINATES OF POINTS IN THE MESH
      SUBROUTINE USER_ANACOS
!
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TOMAWAC, ONLY : UC, VC, NPOIN2
      USE INTERFACE_TOMAWAC, EX_USER_ANACOS => USER_ANACOS
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER  IP
      DOUBLE PRECISION UCONST, VCONST
!
!-----------------------------------------------------------------------
!
      UCONST=1.0D0
      VCONST=1.0D0
!
      DO IP=1,NPOIN2
        UC(IP)=UCONST
        VC(IP)=VCONST
      ENDDO ! IP
!
!-----------------------------------------------------------------------
!
      RETURN
      END
