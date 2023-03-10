!                 ***********************************
                  SUBROUTINE SUSPENSION_CEQQS_GAIA
!                 ***********************************
!
     &  (CSTAEQ,QSS,QSC,CSRATIO,XMVS)
!
!***********************************************************************
! GAIA
!***********************************************************************
!
!>@brief    Computation of ceq from bed load/total load
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param[in,out] CSTAEQ  Equilibrium sediment concentration
!>@param[in]     QSS     Suspended load magnitude
!>@param[in]     QSC     Bed load magnitude
!>@param[in]     CSRATIO Ratio between average and near bed sediment concetration
!>@param[in]     XMVS    Sand density
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_GAIA, EX_CSTAEQ => CSTAEQ, EX_CMAX => CMAX,
     &  EX_CSRATIO=> CSRATIO
      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!

      TYPE(BIEF_OBJ),   INTENT(INOUT)    :: CSTAEQ
      TYPE(BIEF_OBJ),   INTENT(IN)       :: QSS,QSC, CSRATIO
      DOUBLE PRECISION, INTENT(IN)       :: XMVS

!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER                            :: IPOIN
      DOUBLE PRECISION :: UMAG, HTMP,QTMP,QSTOT, CMAX
      !hard coded parameter (in m/s)
      DOUBLE PRECISION, PARAMETER :: UMIN =1.0D-3
      !hard coded parameter. note that this is the volum,e concentration.
      ! conversion to kg_m3is needed
      DOUBLE PRECISION, PARAMETER :: PHIMAX = 0.6D0

      LOGICAL :: WITH_QSS

!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!======================================================================!
!
      !convert maximum concentration to kg/m3.
      CMAX = PHIMAX*XMVS
      DO IPOIN=1,NPOIN
        !calculated near bed refenece concentration
        UMAG = MAX(SQRT(U2D%R(IPOIN)**2 + V2D%R(IPOIN)**2 ),UMIN )
        HTMP = MAX(HN%R(IPOIN),HMIN)
        QTMP = UMAG*HTMP
        QSTOT = QSC%R(IPOIN)
        CSTAEQ%R(IPOIN) = MIN(QSTOT/QTMP*CSRATIO%R(IPOIN),CMAX)
      ENDDO
!

!
!======================================================================!
!======================================================================!
      RETURN
      END SUBROUTINE SUSPENSION_CEQQS_GAIA
