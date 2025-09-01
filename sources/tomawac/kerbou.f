!> @brief COMPUTES THE COUPLING COEFFICIENT.
!!
!! @param[in]     DEPTH WATER DEPTH
!! @param[in]     FREQ1 FREQUENCY OF COMPONENT 1
!! @param[in]     FREQ2 FREQUENCE OF COMPONENT 2
!! @param[in]     TETA1 DIRECTION OF COMPONENT 1
!! @param[in]     TETA2 DIRECTION OF COMPONENT 2
!! @param[in]     XK1   WAVE NUMBER OF COMPONENT 1
!! @param[in]     XK2   WAVE NUMBER OF COMPONENT 2
      DOUBLE PRECISION FUNCTION KERBOU
     &( XK1   , XK2   , FREQ1  , FREQ2  , DEPTH , TETA1 , TETA2 )
!
      USE DECLARATIONS_TOMAWAC, ONLY : DEUPI,GRAVIT
!
      USE INTERFACE_TOMAWAC, EX_KERBOU => KERBOU
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN) :: XK1,XK2,FREQ1,FREQ2,TETA1,TETA2
      DOUBLE PRECISION, INTENT(IN) :: DEPTH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION VAR1,VAR2,VAR3,VAR4,DANG
!
!-----------------------------------------------------------------------
!
      VAR1  = XK1**2
      VAR2  = XK2**2
      VAR3  = XK1*XK2
      VAR4  = DEUPI**2*FREQ1*FREQ2
      DANG  = COS(TETA1-TETA2)
!
      KERBOU = GRAVIT*0.5D0*(VAR1+VAR2+2.D0*VAR3*DANG) +
     &         (VAR4/VAR3)*((VAR1+VAR2)*DANG+VAR3*(1.D0+DANG**2))/DEPTH
!
!-----------------------------------------------------------------------
!
      RETURN
      END
