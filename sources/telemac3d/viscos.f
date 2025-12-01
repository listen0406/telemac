!> @brief INITIALISES VISCOSITIES.
!!
!! @param[in,out] VISCVI TURBULENT VISCOSITY COEFFICIENTS FOR VELOCITIES
!! @param[in,out] VISCTA TURBULENT VISCOSITY COEFFICIENTS FOR TRACERS
!! @param[in]     DNUTAV COEFFICIENT FOR VERTICAL DIFFUSION OF TRACER
!! @param[in]     DNUTAH COEFFICIENT FOR HORIZONTAL DIFFUSION OF TRACER
!! @param[in]     DNUVIV COEFFICIENT FOR VERTICAL DIFFUSION OF VELOCITIES
!! @param[in]     DNUVIH COEFFICIENT FOR HORIZONTAL DIFFUSION OF VELOCITIES
!! @param[in]     NTRAC  NUMBER OF ACTIVE TRACERS
!! @param[in]     ITURBH HORIZONTAL TURBULENCE MODEL (3= K-EPSILON)
!! @param[in]     ITURBV VERTICAL TURBULENCE MODEL (3= K-EPSILON)
      SUBROUTINE VISCOS
     &(VISCVI,VISCTA,DNUTAV,DNUTAH,DNUVIV,DNUVIH,NTRAC,ITURBH,ITURBV)
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)            :: NTRAC
      INTEGER, INTENT(IN)            :: ITURBH,ITURBV
      TYPE (BIEF_OBJ), INTENT(INOUT) :: VISCVI,VISCTA
      DOUBLE PRECISION, INTENT(IN)   :: DNUVIH,DNUVIV
      DOUBLE PRECISION, INTENT(IN)   :: DNUTAH(NTRAC),DNUTAV(NTRAC)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER ITRAC
!
!***********************************************************************
!
!
! VISCVI%ADR(1)%P IS THE X HORIZONTAL VISCOSITY
! VISCVI%ADR(2)%P IS THE Y HORIZONTAL VISCOSITY
! VISCVI%ADR(3)%P IS THE Z (VERTICAL) VISCOSITY
!
! FOR THE TRACERS:
!
! VISCTA%ADR(ITRAC)%P%ADR(1)%P IS THE X HORIZONTAL DIFFUSIVITY FOR THE
!    ACTIVE TRACER NUMBER ITRAC, ETC...
!
      IF(ITURBH.EQ.1) THEN
!
        CALL OS( 'X=C     ',X=VISCVI%ADR(1)%P,C=DNUVIH)
        CALL OS( 'X=C     ',X=VISCVI%ADR(2)%P,C=DNUVIH)
!
        IF(NTRAC.NE.0) THEN
!
          DO ITRAC=1,NTRAC
!
            CALL OS('X=C     ',X=VISCTA%ADR(ITRAC)%P%ADR(1)%P,
     &                         C=DNUTAH(ITRAC))
            CALL OS('X=C     ',X=VISCTA%ADR(ITRAC)%P%ADR(2)%P,
     &                         C=DNUTAH(ITRAC))
!
          ENDDO
!
        ENDIF
!
      ENDIF
!
      IF(ITURBV.EQ.1) THEN
!
        CALL OS( 'X=C     ',X=VISCVI%ADR(3)%P,C=DNUVIV)
!
        IF(NTRAC.NE.0) THEN
!
          DO ITRAC=1,NTRAC
!
            CALL OS ('X=C     ',X=VISCTA%ADR(ITRAC)%P%ADR(3)%P,
     &                          C=DNUTAV(ITRAC))
!
          ENDDO
!
        ENDIF
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
