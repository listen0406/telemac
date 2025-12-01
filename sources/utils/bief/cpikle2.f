!> @brief EXTENDS THE CONNECTIVITY TABLE.
!!        CASE OF A MESH OF PRISMS, IKLE BUILT FROM THE
!!        CONNECTIVITY OF THE TRIANGLE MESH.
!!
!! @param[in,out] IKLE3   3D CONNECTIVITY TABLE
!! @param[in,out] KLEI3   LIKE IKLE3 BUT WITH SWAPPED DIMENSIONS
!! @param[in]     IKLES   2D CONNECTIVITY TABLE WITH DIMENSION (3,NELEM2)
!! @param[in]     NELEM2  NUMBER OF ELEMENTS IN 2D
!! @param[in,out] NELMAX2 MAXIMUM NUMBER OF ELEMENTS IN 2D
!! @param[in]     NPOIN2  NUMBER OF POINTS IN 2D
!! @param[in,out] NPLAN   NUMBER OF PLANES
      SUBROUTINE CPIKLE2
     &(IKLE3,KLEI3,IKLES,NELEM2,NELMAX2,NPOIN2,NPLAN)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)    :: NELEM2,NELMAX2,NPOIN2,NPLAN
      INTEGER, INTENT(IN)    :: IKLES(3,NELEM2)
      INTEGER, INTENT(INOUT) :: IKLE3(NELMAX2,NPLAN-1,6)
      INTEGER, INTENT(INOUT) :: KLEI3(6,NELMAX2,NPLAN-1)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM,I
!
!-----------------------------------------------------------------------
!
!     BOTTOM AND TOP OF ALL LAYERS
!
      IF(NPLAN.GE.2) THEN
        DO I = 1,NPLAN-1
          DO IELEM = 1,NELEM2
            IKLE3(IELEM,I,1) = IKLES(1,IELEM) + (I-1)*NPOIN2
            IKLE3(IELEM,I,2) = IKLES(2,IELEM) + (I-1)*NPOIN2
            IKLE3(IELEM,I,3) = IKLES(3,IELEM) + (I-1)*NPOIN2
            IKLE3(IELEM,I,4) = IKLES(1,IELEM) +  I   *NPOIN2
            IKLE3(IELEM,I,5) = IKLES(2,IELEM) +  I   *NPOIN2
            IKLE3(IELEM,I,6) = IKLES(3,IELEM) +  I   *NPOIN2
            KLEI3(1,IELEM,I) = IKLES(1,IELEM) + (I-1)*NPOIN2
            KLEI3(2,IELEM,I) = IKLES(2,IELEM) + (I-1)*NPOIN2
            KLEI3(3,IELEM,I) = IKLES(3,IELEM) + (I-1)*NPOIN2
            KLEI3(4,IELEM,I) = IKLES(1,IELEM) +  I   *NPOIN2
            KLEI3(5,IELEM,I) = IKLES(2,IELEM) +  I   *NPOIN2
            KLEI3(6,IELEM,I) = IKLES(3,IELEM) +  I   *NPOIN2
          ENDDO
        ENDDO
      ELSE
        WRITE(LU,*) 'CPIKLE2 : MINIMUM OF 2 PLANES NEEDED'
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
