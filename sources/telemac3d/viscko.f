!> @brief COMPUTES THE TURBULENT VISCOSITY
!!        AND TURBULENT THERMAL DIFFUSIVITY
!!        ACCORDING TO K AND EPSILON.
!!
!! @param[in,out] VISCVI  TURBULENT VISCOSITY COEFFICIENTS FOR VELOCITIES
!! @param[in,out] VISCTA  TURBULENT VISCOSITY COEFFICIENTS FOR TRACERS
!! @param[in]     ROTAT   KIND OF L1 NORM OF VORTICITY
!! @param[in]     AK      TURBULENT ENERGY
!! @param[in]     EP      TURBULENT DISSIPATION
!! @param[in]     NTRAC   NUMBER OF TRACERS
!! @param[in]     DNUVIH  COEFFICIENT FOR HORIZONTAL DIFFUSION OF VELOCITIES
!! @param[in]     DNUVIV  COEFFICIENT FOR VERTICAL DIFFUSION OF VELOCITIES
!! @param[in]     DNUTAH  COEFFICIENT FOR HORIZONTAL DIFFUSION OF TRACER
!! @param[in]     DNUTAV  COEFFICIENT FOR VERTICAL DIFFUSION OF TRACER
!! @param[in]     ITURBH  HORIZONTAL TURBULENT MODEL
!! @param[in]     ITURBV  VERTICAL TURBULENT MODEL
!! @param[in,out] T1      WORK ARRAY
!! @param[in,out] T2      WORK ARRAY
!! @param[in]     PRANDTL PRANDTL NUMBER
      SUBROUTINE VISCKO
     &(VISCVI,VISCTA,ROTAT,AK,EP,NTRAC,DNUVIH,DNUVIV,DNUTAH,DNUTAV,
     & ITURBH,ITURBV,T1,T2,PRANDTL)
!
      USE BIEF
      USE INTERFACE_TELEMAC3D, EX_VISCKO => VISCKO
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)          :: NTRAC,ITURBV,ITURBH
      DOUBLE PRECISION, INTENT(IN) :: DNUVIH, DNUVIV,PRANDTL
      DOUBLE PRECISION, INTENT(IN) :: DNUTAH(NTRAC),DNUTAV(NTRAC)
      TYPE(BIEF_OBJ), INTENT(INOUT):: VISCVI, VISCTA,T1,T2
      TYPE(BIEF_OBJ), INTENT(IN)   :: ROTAT, AK, EP
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER ITRAC,I,NPOIN3
!
!***********************************************************************
!
      NPOIN3 = AK%DIM1
!
      CALL OS('X=CY    ',X=T1,Y=AK,C=0.3D0)
      CALL OS('X=CY    ',X=T2,Y=EP,C=0.3D0)
      CALL OS('X=+(Y,Z)',X=T2,Y=T2,Z=ROTAT)
!
      IF(ITURBV.EQ.7) CALL OS('X=Y/Z   ',X=VISCVI%ADR(3)%P,Y=T1,Z=T2)
!
!-----------------------------------------------------------------------
!
      IF(ITURBH.EQ.7) THEN
        IF(ITURBV.EQ.7) THEN
          CALL OS('X=Y     ',X=VISCVI%ADR(1)%P,Y=VISCVI%ADR(3)%P)
        ELSE
          CALL OS('X=Y/Z   ',X=VISCVI%ADR(1)%P,Y=T1,Z=T2)
        ENDIF
      ENDIF
!
!-----------------------------------------------------------------------
!
      IF(NTRAC.GT.0) THEN
        DO ITRAC = 1,NTRAC
!         TURBULENT PRANDTL CLOSURE = 1.0
          IF(ITURBV.EQ.7) THEN
            IF(ABS(PRANDTL-1.D0).LT.1.D-4) THEN
              CALL OS('X=Y+C   ',X=VISCTA%ADR(ITRAC)%P%ADR(3)%P,
     &                           Y=VISCVI%ADR(3)%P,C=DNUTAV(ITRAC))
            ELSE
              DO I=1,NPOIN3
                VISCTA%ADR(ITRAC)%P%ADR(3)%P%R(I)=
     &          VISCVI%ADR(3)%P%R(I)/PRANDTL + DNUTAV(ITRAC)
              ENDDO
            ENDIF
          ENDIF
          IF(ITURBH.EQ.7) THEN
            IF(ABS(PRANDTL-1.D0).LT.1.D-4) THEN
!           HERE PRANDTL TURBULENT = 1.0
              CALL OS('X=Y+C   ',X=VISCTA%ADR(ITRAC)%P%ADR(1)%P,
     &                           Y=VISCVI%ADR(1)%P,C=DNUTAH(ITRAC))
              CALL OS('X=Y     ',X=VISCTA%ADR(ITRAC)%P%ADR(2)%P,
     &                           Y=VISCTA%ADR(ITRAC)%P%ADR(1)%P)
            ELSE
              DO I=1,NPOIN3
                VISCTA%ADR(ITRAC)%P%ADR(1)%P%R(I)=
     &          VISCVI%ADR(1)%P%R(I)/PRANDTL + DNUTAH(ITRAC)
              ENDDO
              CALL OS('X=Y     ',X=VISCTA%ADR(ITRAC)%P%ADR(2)%P,
     &                           Y=VISCTA%ADR(ITRAC)%P%ADR(1)%P)
            ENDIF
          ENDIF
        ENDDO
      ENDIF
!
!-----------------------------------------------------------------------
!
!     FINAL VALUE OF HORIZONTAL AND VERTICAL DIFFUSION FOR VELOCITIES
!
      IF(ITURBH.EQ.7) THEN
        CALL OS('X=X+C   ',X=VISCVI%ADR(1)%P,C=DNUVIH)
        CALL OS('X=Y     ',X=VISCVI%ADR(2)%P,Y=VISCVI%ADR(1)%P)
      ENDIF
      IF(ITURBV.EQ.7) CALL OS('X=X+C   ',X=VISCVI%ADR(3)%P,C=DNUVIV)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
