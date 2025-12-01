!> @brief INITIALISES K AND EPSILON.
!!
!! @note FRICTION LAWS :
!!
!! @note KFROT = 0:  NO FRICTION   (NOT CODED)
!!
!! @note KFROT = 1:  LINEAR LAW      (NOT CODED)
!!
!! @note KFROT = 2:  LAW OF CHEZY
!!
!! @note KFROT = 3:  LAW OF STRICKLER
!!
!! @note KFROT = 4:  LAW OF MANNING
!!
!! @note KFROT = 5:  LAW OF NIKURADSE
!!
!! @param[in,out] AK     TURBULENT KINETIC ENERGY
!! @param[in,out] EP     TURBULENT DISSIPATION
!! @param[in]     U      X-COMPONENT OF VELOCITY
!! @param[in]     V      Y-COMPONENT OF VELOCITY
!! @param[in]     H      WATER DEPTH
!! @param[in]     NPOIN  NUMBER OF POINTS
!! @param[in]     KFROT  KEY-WORD: "LAW OF BOTTOM FRICTION"
!!                       1:CHEZY 2:LINEAIRE 3:STRICKLER
!! @param[in]     CMU    CONSTANT IN K-EPSILON MODEL
!! @param[in]     C2     CONSTANT IN K-EPSILON MODEL
!! @param[in]     ESTAR  CONSTANT IN K-EPSILON MODEL
!! @param[in]     SCHMIT SCHMITT NUMBER
!! @param[in]     EMIN   MINIMUM EPSILON IF CLIPPING
!! @param[in]     CF     ADIMENSIONAL FRICTION COEFFICIENT
      SUBROUTINE AKEPIN
     &(AK,EP,U,V,H,NPOIN,KFROT,CMU,C2,ESTAR,SCHMIT,EMIN,CF)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPOIN,KFROT
      DOUBLE PRECISION, INTENT(INOUT) :: AK(NPOIN),EP(NPOIN)
      DOUBLE PRECISION, INTENT(IN) :: EMIN,CMU,C2,ESTAR,SCHMIT
      DOUBLE PRECISION, INTENT(IN) :: U(NPOIN),V(NPOIN),H(NPOIN),CF(*)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER K
!
      DOUBLE PRECISION HAUT,USTAR,CEPS
!
      INTRINSIC SQRT,MAX
!
!-----------------------------------------------------------------------
!
!     INITIALISATION OF K AND EPSILON
!
!     *******************
      IF(KFROT.EQ.0) THEN
!     *******************
!
        WRITE(LU,101)
101     FORMAT(1X,'AKEPIN IS NOT PROVIDED WITHOUT BOTTOM FRICTION')
        CALL PLANTE(1)
        STOP
!
!     ****
      ELSE
!     ****
!
        DO K=1,NPOIN
          HAUT  = MAX(H(K),1.D-4)
          USTAR = SQRT( 0.5D0 * CF(K) * ( U(K)**2 + V(K)**2 ) )
          CEPS  = C2*SQRT(CMU)/SQRT(ESTAR*SCHMIT)/(0.5D0*CF(K))**0.75D0
          AK(K) = C2*USTAR**2/(0.5D0*CF(K)*CEPS)
          EP(K) = MAX( USTAR**3/(HAUT*SQRT(0.5D0*CF(K))) , EMIN )
        ENDDO
!
!     *****
      ENDIF
!     *****
!
!-----------------------------------------------------------------------
!
      RETURN
      END
