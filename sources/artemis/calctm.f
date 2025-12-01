!> @brief COMPUTES VARIOUS ESTIMATES OF THE MEAN WAVE
!!        PERIOD :
!!        T01 = M0/M1;
!!        T02 = SQRT(M0/M2);
!!        TM.
!!        (DEFINITIONS IN THE LIST OF PARAMETERS ESTABLISHED
!!        BY THE IAHR)
      SUBROUTINE CALCTM
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_ARTEMIS
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
      DOUBLE PRECISION PONDER
!
!     INTRINSIC SQRT, ATAN2, MOD, ABS, COS, SIN
!
!-----------------------------------------------------------------------
!
! STRUCTURES
!
!
!-----------------------------------------------------------------------
!
      PONDER = 1.D0
!
!=======================================================================
! COMPUTES M0 MOMENTUM AND STORES IT IN T2
!=======================================================================
!
      CALL OS('X=YZ    ', X=T1 , Y=HHO  , Z=HHO)
      CALL OS('X=CX    ', X=T1 , C=PONDER)
      CALL OS('X=Y+Z   ', X=T2 , Y=HALE , Z=T1)
!
!=======================================================================
! T01 = M0 / M1 (adverage period from adverae frequency)
!=======================================================================
!
      CALL OS('X=Y     ', X=T3 , Y=T01)
      CALL OS('X=Y/Z   ', X=T01, Y=T2, Z=T3)
!
!=======================================================================
! T02 = SQRT( M0 / M2 ) (~ 0 - crossing period Tz)
!=======================================================================
!
      CALL OS('X=Y     ', X=T3 , Y=T02)
      CALL OS('X=Y/Z   ', X=T1 , Y=T2, Z=T3)
      CALL OS('X=SQR(Y)', X=T02, Y=T1)
!
!=======================================================================
! TM =  MT1 / M0 (adverage period)
!=======================================================================
!
      CALL OS('X=Y     ', X=T3 , Y=TM)
      CALL OS('X=Y/Z   ', X=TM , Y=T3 , Z=T2)
!
!
!=======================================================================
! MEAN DIRECTION: INCI
!=======================================================================
!
      CALL OS('X=A(Y,Z)', X=INCI, Y=MSIN, Z=MCOS)
!
      RETURN
      END
