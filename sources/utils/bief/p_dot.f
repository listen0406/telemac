!> @brief SCALAR PRODUCT OF VECTORS X AND Y (SIZE NPOIN)
!!        TAKING PARALLELISM INTO ACCOUNT.
!!
!! @param[in]     NPOIN SIZE OF X AND Y
!! @param[in]     X     VECTOR
!! @param[in]     Y     VECTOR
!! @param[in]     IFAC  FAC=1/(NUMBER OF NEIGHBOURING SUB-DOMAINS)
      DOUBLE PRECISION FUNCTION P_DOT
     &(NPOIN,X,Y,IFAC)
!
      USE BIEF, EX_P_DOT => P_DOT
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!!++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
!
      INTEGER, INTENT(IN) :: NPOIN
!
      DOUBLE PRECISION, INTENT(IN) :: X(NPOIN),Y(NPOIN)
      INTEGER, INTENT(IN)          :: IFAC(NPOIN)
!
!!++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
!
      INTEGER I
!
!-----------------------------------------------------------------------
!
      P_DOT = 0.D0
!
      DO I = 1 , NPOIN
        P_DOT = P_DOT + X(I) * Y(I) * IFAC(I)
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END

