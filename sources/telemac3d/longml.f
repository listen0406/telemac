!> @brief COMPUTES (MIXING LENGTH) ** 2  ACCORDING TO
!!        DIFFERENT MODELS.
!!        SEE : RODI, TURBULENCE MODELS AND THEIR APPLICATIONS
!!        IN HYDRAULICS.
!!
!! @param[in,out] LM2    SQUARE MIXING LENGTH
!! @param[in]     Z      ELEVATION OF REAL 3D MESH POINTS ABOVE BOTTOM
!! @param[in]     HN     WATER DEPTH AT TIME N
!! @param[in]     NPOIN3 NUMBER OF 3D POINTS
!! @param[in]     NPOIN2 NUMBER OF POINTS IN 2D
!! @param[in]     NPLAN  NUMBER OF PLANES IN THE 3D MESH OF PRISMS
!! @param[in]     MIXING MIXING LENGTH MODEL
!! @param[in]     KARMAN KARMAN CONSTANT
      SUBROUTINE LONGML
     & (LM2,Z,HN,NPOIN3,NPOIN2,NPLAN,MIXING,KARMAN)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NPOIN3,NPOIN2,NPLAN,MIXING
!
      DOUBLE PRECISION, INTENT(INOUT) :: LM2(NPOIN3)
      DOUBLE PRECISION, INTENT(IN)    :: Z(NPOIN3),HN(NPOIN2),KARMAN
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,IPLAN,I3D
      DOUBLE PRECISION LMM,HH
!
!***********************************************************************
!
      IF(MIXING.EQ.1) THEN
!
!     PRANDTL'S MODEL
!
      DO I=1,NPOIN2
        DO IPLAN=1,NPLAN
          I3D = I + (IPLAN-1)*NPOIN2
          IF(Z(I3D).LE.0.2D0*HN(I)) THEN
            LM2(I3D)=(KARMAN*Z(I3D))**2
          ELSE
            LM2(I3D)=(0.2D0*KARMAN*HN(I))**2
          ENDIF
        ENDDO
      ENDDO
!
      ELSEIF(MIXING.EQ.3) THEN
!
!     NEZU AND NAKAGAWA MODEL
!
        DO I=1,NPOIN2
          DO IPLAN=1,NPLAN
            I3D = I + (IPLAN-1)*NPOIN2
            HH=MAX(HN(I),1.D-6)
            LM2(I3D)=(1.D0-Z(I3D)/HH)*(KARMAN*Z(I3D))**2
            LM2(I3D)=MAX(LM2(I3D),0.D0)
          ENDDO
        ENDDO
!
!     QUETIN MODEL (1977) : EOLE MODEL
!
      ELSEIF(MIXING.EQ.5) THEN
!
        DO I=1,NPOIN2
          DO IPLAN=1,NPLAN
            I3D = I + (IPLAN-1)*NPOIN2
            LMM=1.D0/(KARMAN*Z(I3D)+1.D-7)+
     &          1.D0/(0.65D0*(HN(I)-Z(I3D))+1.D-7)
            LM2(I3D)=(1.D0/LMM)**2
          ENDDO
        ENDDO
!
!     TSANIS MODEL (1989)
!
      ELSEIF(MIXING.EQ.6) THEN
!
        DO I=1,NPOIN2
          DO IPLAN=1,NPLAN
            I3D = I + (IPLAN-1)*NPOIN2
            IF(Z(I3D).LE.0.2D0*HN(I)) THEN
              LM2(I3D)=(KARMAN*Z(I3D))**2
            ELSEIF(Z(I3D).GE.0.8D0*HN(I)) THEN
              LM2(I3D)=(KARMAN*(HN(I)-Z(I3D)))**2
            ELSE
              LM2(I3D)=(0.2D0*KARMAN*HN(I))**2
            ENDIF
          ENDDO
        ENDDO
!
      ELSE
!
        WRITE(LU,12) MIXING
        CALL PLANTE(1)
        STOP
!
      ENDIF
!
!-----------------------------------------------------------------------
!
12    FORMAT('LONGML: UNEXPECTED PARAMETER MIXING: ',I2)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
