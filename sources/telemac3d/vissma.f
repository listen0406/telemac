!> @brief INITIALISES VISCOSITIES
!!        FOR THE SMAGORINSKI MODEL.
!!
!! @param[in,out] VISCVI  TURBULENT VISCOSITY COEFFICIENTS FOR VELOCITIES
!! @param[in,out] VISCTA  TURBULENT VISCOSITY COEFFICIENTS FOR TRACERS
!! @param[in]     DNUTAH  COEFFICIENT FOR HORIZONTAL DIFFUSION OF TRACER
!! @param[in]     DNUVIH  COEFFICIENT FOR HORIZONTAL DIFFUSION OF VELOCITIES
!! @param[in]     DNUVIV  COEFFICIENT FOR VERTICAL DIFFUSION OF VELOCITIES
!! @param[in]     DNUTAV  COEFFICIENT FOR VERTICAL DIFFUSION OF TRACER
!! @param[in]     U       COMPONENT OF VELOCITY
!! @param[in]     V       COMPONENT OF VELOCITY
!! @param[in]     W       COMPONENT OF VELOCITY
!! @param[in,out] TRAV1   WORK ARRAY
!! @param[in,out] TRAV2   WORK ARRAY
!! @param[in,out] TRAV3   WORK ARRAY
!! @param[in,out] TRAV4   WORK ARRAY
!! @param[in,out] TRAV5   WORK ARRAY
!! @param[in,out] TRAV6   WORK ARRAY
!! @param[in,out] SVIDE   VOID STRUCTURE
!! @param[in,out] MESH3   3D MESH
!! @param[in]     IELM3   TYPE OF ELEMENT
!! @param[in]     NTRAC   NUMBER OF ACTIVE TRACERS
!! @param[in]     MSK     IF YES, THERE IS MASKED ELEMENTS
!! @param[in]     MASKEL  MASKING OF ELEMENTS
!!                        =1. : NORMAL   =0. : MASKED ELEMENT
!! @param[in]     ITURBV  VERTICAL TURBULENCE MODEL
!! @param[in]     PRANDTL PRANDTL NUMBER
      SUBROUTINE VISSMA
     &(VISCVI,VISCTA,DNUTAH,DNUVIH,DNUVIV,DNUTAV,
     & U,V,W,TRAV1,TRAV2,TRAV3,TRAV4,TRAV5,TRAV6,
     & SVIDE,MESH3,IELM3,NTRAC,MSK,MASKEL,ITURBV,PRANDTL)
!
      USE BIEF
      USE INTERFACE_TELEMAC3D, EX_VISSMA => VISSMA
      USE DECLARATIONS_TELEMAC
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)            :: NTRAC,ITURBV
      INTEGER, INTENT(IN)            :: IELM3
      LOGICAL, INTENT(IN)            :: MSK
      TYPE (BIEF_OBJ), INTENT(IN)    :: U, V, W
      TYPE (BIEF_OBJ), INTENT(INOUT) :: VISCVI, VISCTA
      TYPE (BIEF_OBJ), INTENT(INOUT) :: TRAV1, TRAV2, TRAV3, TRAV4
      TYPE (BIEF_OBJ), INTENT(INOUT) :: TRAV5      !  NUSMAG
      TYPE (BIEF_OBJ), INTENT(INOUT) :: TRAV6
      TYPE (BIEF_OBJ), INTENT(IN)    :: MASKEL
      TYPE (BIEF_OBJ), INTENT(INOUT) :: SVIDE
      TYPE (BIEF_MESH)               :: MESH3
      DOUBLE PRECISION, INTENT(IN)   :: DNUVIH,DNUVIV,PRANDTL
      DOUBLE PRECISION, INTENT(IN)   :: DNUTAH(NTRAC),DNUTAV(NTRAC)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER ITRAC,I,NPOIN3
!
!***********************************************************************
!
! INITIALISES VISCOSITIES
!
! VISCVI%ADR(1)%P IS THE X HORIZONTAL VISCOSITY
! VISCVI%ADR(2)%P IS THE Y HORIZONTAL VISCOSITY
! VISCVI%ADR(3)%P IS THE Z (VERTICAL) VISCOSITY
!
! FOR THE TRACERS:
!
! VISCTA%ADR(ITRAC)%P%ADR(1)%P IS THE X HORIZONTAL DIFFUSIVITY FOR THE
!     TRACER NUMBER ITRAC, ETC...
!
!***********************************************************************
!
      NPOIN3 = U%DIM1
!
      IF(ITURBV.NE.4) THEN
!
        CALL CPSTVC(U,TRAV5)
        CALL SMAGO(U,V,TRAV1,TRAV2,TRAV3,TRAV4,TRAV5,MESH3,IELM3,
     &             MSK,MASKEL)
!
!       VISCOSITY COMPUTED BY SMAGORINSKI : IN TRAV5
!
        CALL OS('X=Y+C   ',X=VISCVI%ADR(1)%P,Y=TRAV5,C=DNUVIH)
        CALL OS('X=Y+C   ',X=VISCVI%ADR(2)%P,Y=TRAV5,C=DNUVIH)
!
        IF(NTRAC.NE.0) THEN
          IF(ABS(PRANDTL-1.D0).LT.1.D-4) THEN
!           HERE PRANDTL TURBULENT = 1.0
            DO ITRAC=1,NTRAC
              CALL OS('X=Y+C   ',X=VISCTA%ADR(ITRAC)%P%ADR(1)%P,
     &                           Y=TRAV5,C=DNUTAH(ITRAC))
              CALL OS('X=Y     ',X=VISCTA%ADR(ITRAC)%P%ADR(2)%P,
     &                           Y=VISCTA%ADR(ITRAC)%P%ADR(1)%P)
            ENDDO
          ELSE
            DO ITRAC=1,NTRAC
              DO I=1,NPOIN3
                VISCTA%ADR(ITRAC)%P%ADR(1)%P%R(I)=
     &          TRAV5%R(I)/PRANDTL + DNUTAH(ITRAC)
              ENDDO
              CALL OS('X=Y     ',X=VISCTA%ADR(ITRAC)%P%ADR(2)%P,
     &                           Y=VISCTA%ADR(ITRAC)%P%ADR(1)%P)
            ENDDO
          ENDIF
        ENDIF
!
      ELSE !ITURBV=4 -> 3D SMAGORINSKI
!
        CALL SMAGO3D(U,V,W,TRAV1,TRAV2,TRAV3,TRAV4,TRAV5,TRAV6,
     &               SVIDE,MESH3,IELM3,MSK,MASKEL)
!
        CALL OS('X=Y+C   ',X=VISCVI%ADR(1)%P,Y=TRAV5,C=DNUVIH)
        CALL OS('X=Y+C   ',X=VISCVI%ADR(2)%P,Y=TRAV5,C=DNUVIH)
        CALL OS('X=Y+C   ',X=VISCVI%ADR(3)%P,Y=TRAV5,C=DNUVIV)
!
        IF(NTRAC.NE.0) THEN
          IF(ABS(PRANDTL-1.D0).LT.1.D-4) THEN
!           HERE PRANDTL TURBULENT = 1.0
            DO ITRAC=1,NTRAC
              CALL OS('X=Y+C   ',X=VISCTA%ADR(ITRAC)%P%ADR(1)%P,
     &                           Y=TRAV5,C=DNUTAH(ITRAC))
              CALL OS('X=Y     ',X=VISCTA%ADR(ITRAC)%P%ADR(2)%P,
     &                           Y=VISCTA%ADR(ITRAC)%P%ADR(1)%P)
              CALL OS('X=Y+C   ',X=VISCTA%ADR(ITRAC)%P%ADR(3)%P,
     &                           Y=TRAV5,C=DNUTAV(ITRAC))
            ENDDO
          ELSE
            DO ITRAC=1,NTRAC
              DO I=1,NPOIN3
                VISCTA%ADR(ITRAC)%P%ADR(1)%P%R(I)=
     &          TRAV5%R(I)/PRANDTL + DNUTAH(ITRAC)
              ENDDO
              CALL OS('X=Y     ',X=VISCTA%ADR(ITRAC)%P%ADR(2)%P,
     &                           Y=VISCTA%ADR(ITRAC)%P%ADR(1)%P)
              DO I=1,NPOIN3
                VISCTA%ADR(ITRAC)%P%ADR(3)%P%R(I)=
     &          TRAV5%R(I)/PRANDTL + DNUTAV(ITRAC)
              ENDDO
            ENDDO
          ENDIF
        ENDIF
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
