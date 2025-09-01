!> @brief COMPUTES THE TENSORIAL DISPERSION COEFFICIENTS
!!        ACCORDING TO THE LONGITUDINAL AND TRANSVERSE
!!        COEFFICIENTS.
!!
!! @param[in,out] VISC   COEFFICIENTS OF DISPERSION TENSOR VISC(NPOIN,3)
!! @param[in]     U      X-COMPONENT OF VELOCITY
!! @param[in]     V      Y-COMPONENT OF VELOCITY
!! @param[in]     H      WATER DEPTH
!! @param[in]     CF     ADIMENSIONAL FRICTION COEFFICIENT
!! @param[in]     ELDER  ADIMENSIONAL DISPERSION COEFFICIENTS
!! @param[in]     PROPNU LAMINAR VISCOSITY
      SUBROUTINE DISPER
     &( VISC , U , V , H , CF , ELDER , PROPNU )
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN)  :: ELDER(2),PROPNU
      DOUBLE PRECISION, INTENT(IN)  :: H(*),CF(*),U(*),V(*)
      TYPE(BIEF_OBJ), INTENT(INOUT) :: VISC
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,NPOIN,NPX
!
      DOUBLE PRECISION KL,KT,COST,SINT,NORMV,USTAR,HC
!
      INTRINSIC SQRT,MAX
!
!-----------------------------------------------------------------------
! COMPUTES DISPERSION COEFFICIENTS
!-----------------------------------------------------------------------
!
      NPOIN = VISC%DIM1
      NPX   = VISC%MAXDIM1
!
      DO I=1,NPOIN
!
        NORMV = MAX(SQRT(U(I)**2+V(I)**2),1.D-6)
        COST = U(I)/NORMV
        SINT = V(I)/NORMV
        USTAR = SQRT( 0.5D0 * CF(I) * ( U(I)**2 + V(I)**2 ) )
        HC=MAX(0.D0,H(I))
        KL = ELDER(1) * USTAR * HC
        KT = ELDER(2) * USTAR * HC
        VISC%R(I      ) = PROPNU + ( KL - KT ) * COST**2    + KT
        VISC%R(I+NPX  ) = PROPNU + ( KT - KL ) * COST**2    + KL
        VISC%R(I+2*NPX) = PROPNU + ( KL - KT ) * COST*SINT
!
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END

