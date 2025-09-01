!> @brief LIMITS VISCOSITY ON TIDAL FLATS.
!!
!! @param[in,out] VISCVI DYNAMIC VISCOSITY COEFFICIENTS FOR VELOCITIES
!! @param[in,out] VISCTA DYNAMIC VISCOSITY COEFFICIENTS FOR TRACERS
!! @param[in]     H      WATER DEPTH
!! @param[in]     NPLAN  NUMBER OF PLANES IN THE 3D MESH
!! @param[in]     NPOIN2 NUMBER OF 2D POINTS
!! @param[in]     NTRAC  NUMBER OF ACTIVE TRACERS
!! @param[in]     HLIM   THRESHOLD FOR VISCOSITY CORRECTION ON TIDAL FLATS
      SUBROUTINE VISCLIP
     & (VISCVI,VISCTA,H,NPLAN,NPOIN2,NTRAC,HLIM)
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)            ::  NPOIN2, NPLAN
      INTEGER, INTENT(IN)            :: NTRAC
      DOUBLE PRECISION, INTENT(IN)   :: HLIM
      TYPE (BIEF_OBJ), INTENT(INOUT) :: VISCVI, VISCTA
      TYPE (BIEF_OBJ), INTENT(IN)    :: H
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IPLAN,I,ITRAC
      DOUBLE PRECISION COR
!
!***********************************************************************
!
!     LIMITS TURBULENT VISCOSITY ON TIDAL FLATS
!
      DO I=1,NPOIN2
        IF(H%R(I).LT.HLIM) THEN
          COR=(MAX(H%R(I),0.D0)/HLIM)**2
          DO IPLAN=1,NPLAN
            VISCVI%ADR(1)%P%R(I+(IPLAN-1)*NPOIN2)=
     &      VISCVI%ADR(1)%P%R(I+(IPLAN-1)*NPOIN2)*COR
            VISCVI%ADR(2)%P%R(I+(IPLAN-1)*NPOIN2)=
     &      VISCVI%ADR(2)%P%R(I+(IPLAN-1)*NPOIN2)*COR
            VISCVI%ADR(3)%P%R(I+(IPLAN-1)*NPOIN2)=
     &      VISCVI%ADR(3)%P%R(I+(IPLAN-1)*NPOIN2)*COR
          ENDDO
        ENDIF
      ENDDO
!
!-----------------------------------------------------------------------
!
      IF(NTRAC.GT.0) THEN
!
        DO ITRAC=1,NTRAC
!
          DO I=1,NPOIN2
            IF(H%R(I).LT.HLIM) THEN
              COR=(MAX(H%R(I),0.D0)/HLIM)**2
              DO IPLAN=1,NPLAN
                VISCTA%ADR(ITRAC)%P%ADR(1)%P%R(I+(IPLAN-1)*NPOIN2)=
     &          VISCTA%ADR(ITRAC)%P%ADR(1)%P%R(I+(IPLAN-1)*NPOIN2)*COR
                VISCTA%ADR(ITRAC)%P%ADR(2)%P%R(I+(IPLAN-1)*NPOIN2)=
     &          VISCTA%ADR(ITRAC)%P%ADR(2)%P%R(I+(IPLAN-1)*NPOIN2)*COR
                VISCTA%ADR(ITRAC)%P%ADR(3)%P%R(I+(IPLAN-1)*NPOIN2)=
     &          VISCTA%ADR(ITRAC)%P%ADR(3)%P%R(I+(IPLAN-1)*NPOIN2)*COR
              ENDDO
            ENDIF
          ENDDO
!
        ENDDO
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
