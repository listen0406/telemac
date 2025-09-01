!> @brief COMPUTES THE COEFFICIENT THAT NORMALISES THE DIRECTIONAL
!!        SPREADING FUNCTION IN COS **2.S (TETA-TETA0).
!!
!! @verbatim
!!                               GAMMA( SS + 0.5)
!!        DELFRA(SS) = SQRT(PI)  ----------------
!!                               GAMMA( SS + 1. )
!! @endverbatim
!!
!! @param[in]     SS EXPONENT OF THE DIRECTIONAL SPREADING FUNCTION
      FUNCTION DELFRA
     &( SS    )
!
      USE INTERFACE_TOMAWAC, EX_DELFRA => DELFRA
      USE DECLARATIONS_TOMAWAC, ONLY : DEUPI
      IMPLICIT NONE
!
!.....VARIABLES IN ARGUMENT
!     """""""""""""""""""""
      DOUBLE PRECISION DELFRA, SS
!
!.....EXTERNAL FUNCTIONS
!     """"""""""""""""""
!      DOUBLE PRECISION GAMMLN
!      EXTERNAL         GAMMLN
!
!
      DELFRA=SQRT(DEUPI/2.D0)
     &      *EXP(GAMMLN(SS+0.5D0,DEUPI)-GAMMLN(SS+1.D0,DEUPI))
!
      RETURN
      END
