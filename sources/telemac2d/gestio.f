!> @brief MANAGES THE ALLOCATION OF ARRAYS
!!        DEPENDING ON THE SELECTED EQUATIONS.
!!
!! @warning DOES NOT WORK IF USES SCHEMES OTHER THAN
!!          CHARACTERISTICS FOR ADVECTION
!!
!! @param[in,out] U      X-COMPONENT OF VELOCITY
!! @param[in,out] V      Y-COMPONENT OF VELOCITY
!! @param[in,out] C      CELERITY
!! @param[in]     T      BLOCK OF TRACERS
!! @param[in]     AK     TURBULENT KINETIC ENERGY
!! @param[in]     EP     TURBULENT ENERGY DISSIPASSION
!! @param[in]     VISCSA
!! @param[in,out] UTILD  X-COMPONENT OF VELOCITY BEFORE CURRENT STEP
!! @param[in,out] VTILD  Y-COMPONENT OF VELOCITY BEFORE CURRENT STEP
!! @param[in,out] CTILD  CELERITY BEFORE CURRENT STEP
!! @param[in,out] TTILD  BLOCK OF TRACERS BEFORE CURRENT STEP
!! @param[in,out] AKTILD TURBULENT KINETIC BEFORE CURRENT STEP
!! @param[in,out] EPTILD TURBULENT ENERGY DISSIPASSION BEFORE CURRENT STEP
!! @param[in,out] NUTILD NU OF SA MODEL BEFORE CURRENT STEP
!! @param[in]     TRAC   LOGICAL, YES IF THERE ARE TRACERS
!! @param[in]     PROPA  IF PROPA=.FALSE. : NO PROPAGATION STEP
!! @param[in]     CONVV  LOGICAL ARRAY SAYING IF A VARIABLE IS ADVECTED OR NOT
!! @param[in]     ITURB  TURBULENCE MODEL 1: LAMINAR, CONSTANT COEFFICIENT
!!                       2: MIXING LENGTH
!!                       3: K-EPSILON
!!                       6: SPALART-ALLMARAS
!! @param[in]     IETAPE FRACTIONAL STEP NUMBER
      SUBROUTINE GESTIO
     &(U,V,C,T,AK,EP,VISCSA,UTILD,VTILD,CTILD,TTILD,AKTILD,EPTILD,
     & NUTILD,TRAC,PROPA,CONVV,ITURB,IETAPE)
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)           :: ITURB,IETAPE
      LOGICAL, INTENT(IN)           :: TRAC,CONVV(4),PROPA
      TYPE(BIEF_OBJ), INTENT(IN)    :: T,AK,EP,VISCSA
      TYPE(BIEF_OBJ), INTENT(INOUT) :: U,V,C
      TYPE(BIEF_OBJ), INTENT(INOUT) :: UTILD,VTILD,CTILD,TTILD
      TYPE(BIEF_OBJ), INTENT(INOUT) :: AKTILD,EPTILD,NUTILD
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!----------------------------------------------------------------------
!    ARRAYS DEPENDING ON THE SELECTED EQUATIONS
!-----------------------------------------------------------------------
!
!    ADVECTION
!
      IF(IETAPE.EQ.3) THEN
!
        IF(.NOT.CONVV(1)) THEN
          CALL OS( 'X=Y     ' , X=UTILD , Y=U )
          CALL OS( 'X=Y     ' , X=VTILD , Y=V )
        ENDIF
        IF(.NOT.CONVV(2)) THEN
          CALL OS( 'X=Y     ' , X=CTILD , Y=C )
        ENDIF
        IF(TRAC.AND.(.NOT.CONVV(3))) THEN
          CALL OS( 'X=Y     ' , X=TTILD , Y=T )
        ENDIF
        IF(ITURB.EQ.3.AND.(.NOT.CONVV(4))) THEN
          CALL OS( 'X=Y     ' , X=AKTILD , Y=AK )
          CALL OS( 'X=Y     ' , X=EPTILD , Y=EP )
        ENDIF
        IF(ITURB.EQ.6.AND.(.NOT.CONVV(4))) THEN
          CALL OS( 'X=Y     ' , X=NUTILD , Y=VISCSA )
        ENDIF
!
      ENDIF
!
!-----------------------------------------------------------------------
!
!    PROPAGATION
!
      IF(IETAPE.EQ.6) THEN
!
            IF(.NOT.PROPA) THEN
!
              CALL OS( 'X=Y     ' , X=U , Y=UTILD )
              CALL OS( 'X=Y     ' , X=V , Y=VTILD )
              CALL OS( 'X=Y     ' , X=C , Y=CTILD )
!
            ENDIF
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
