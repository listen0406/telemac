!                 ***********************************
                  SUBROUTINE SUSPENSION_CEQQS_GAIA
!                 ***********************************
!
     &  (CSTAEQ,QSS,QSC,CSRATIO,XMVS,ISAND)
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
!>@param[in]     ISAND   Number of the sand fraction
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
      INTEGER,          INTENT(IN)       :: ISAND

!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER                            :: IPOIN
      DOUBLE PRECISION :: UMAG,HTMP,QTMP,QSTOT,CMAX,RATIO_SAND_FRAC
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
        !There is a a multiplication with ratio_sand in bedload_formula_gaia
        !Here we undo it, because it is done again in bed1_supsension_erode
        RATIO_SAND_FRAC=RATIO_SAND(ISAND,1,IPOIN)
        IF (RATIO_SAND_FRAC.GT.0.D0) THEN
          QSTOT=QSTOT/RATIO_SAND_FRAC 
        ELSE
          QSTOT = 0.D0
        ENDIF
        CSTAEQ%R(IPOIN) = MIN(QSTOT/QTMP*CSRATIO%R(IPOIN),CMAX)
      ENDDO
!

!
!======================================================================!
!======================================================================!
      RETURN
      END SUBROUTINE SUSPENSION_CEQQS_GAIA
