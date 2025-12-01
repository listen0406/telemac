!> @brief SET THE NAMES OF THE ATMOSPHERIC DATA
!!
!! @warning CAN BE ADAPTED BY USER TO USE DIFFERENT NAMES
!!
!! @param[in,out] U_NAME NAME OF THE WIND ALONG X
!! @param[in,out] V_NAME NAME OF THE WIND ALONG Y
!! @param[in,out] P_NAME NAME OF THE ATMOSPHERIC PRESSURE
!! @param[in,out] T_NAME NAME OF THE AIR TEMPERATURE
      SUBROUTINE METEO_SET_VAR_NAMES
     &(U_NAME,V_NAME,P_NAME,T_NAME)
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=16), INTENT(INOUT) :: U_NAME,V_NAME,P_NAME,T_NAME
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      U_NAME ='WIND VELOCITY U '
      V_NAME ='WIND VELOCITY V '
      P_NAME ='SURFACE PRESSURE'
      T_NAME ='AIR TEMPERATURE '
!
!-----------------------------------------------------------------------
!
      RETURN
      END
