!> @brief releasing and removing particles in the mesh.
!!
!! @param[in,out] XFLOT     ABSCISSAE OF THE POSITIONS OF FLOATING BODIES
!! @param[in,out] YFLOT     ORDINATES OF THE POSITIONS OF FLOATING BODIES
!! @param[in,out] NFLOT     NUMBER OF FLOATS
!! @param[in,out] NFLOT_MAX MAXIMUM NUMBER OF FLOATS
!! @param[in]     X         ABSCISSAE OF THE MESH POINTS
!! @param[in]     Y         ORDINATES OF THE MESH POINTS
!! @param[in]     IKLE      CONNECTIVITY TABLE
!! @param[in]     NELEM     NUMBER OF ELEMENT
!! @param[in]     NELMAX    MAXIMUM NUMBER OF ELEMENTS
!! @param[in]     NPOIN     NUMBER OF POINTS IN THE MESH
!! @param[in,out] TAGFLO    TAG FOR EACH FLOAT
!! @param[in,out] CLSFLO    CLASS FOR EACH FLOAT
!! @param[in,out] SHPFLO    BARYCENTRIC COORDINATES OF FLOATS IN THEIR
!!                          ELEMENTS.
!! @param[in,out] ELTFLO    NUMBERS OF ELEMENTS WHERE ARE THE FLOATS
!! @param[in,out] MESH      MESH STRUCTURE
!! @param[in]     LT        CURRENT TIME STEP
!! @param[in]     NIT       NUMBER OF TIME STEPS
!! @param[in]     AT        TIME
      SUBROUTINE USER_FLOT
     &(XFLOT,YFLOT,NFLOT,NFLOT_MAX,X,Y,IKLE,NELEM,NELMAX,NPOIN,
     & TAGFLO,CLSFLO,SHPFLO,ELTFLO,MESH,LT,NIT,AT)
!
      USE BIEF
      USE STREAMLINE, ONLY : ADD_PARTICLE,DEL_PARTICLE
      USE INTERFACE_PARALLEL, ONLY : P_SUM
      USE ALGAE_TRANSP
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NPOIN,NIT,NFLOT_MAX,LT
      INTEGER, INTENT(IN)             :: NELEM,NELMAX
      INTEGER, INTENT(IN)             :: IKLE(NELMAX,3)
      INTEGER, INTENT(INOUT)          :: NFLOT
      INTEGER, INTENT(INOUT)          :: TAGFLO(NFLOT_MAX)
      INTEGER, INTENT(INOUT)          :: CLSFLO(NFLOT_MAX)
      INTEGER, INTENT(INOUT)          :: ELTFLO(NFLOT_MAX)
      DOUBLE PRECISION, INTENT(IN)    :: X(NPOIN),Y(NPOIN),AT
      DOUBLE PRECISION, INTENT(INOUT) :: XFLOT(NFLOT_MAX)
      DOUBLE PRECISION, INTENT(INOUT) :: YFLOT(NFLOT_MAX)
      DOUBLE PRECISION, INTENT(INOUT) :: SHPFLO(3,NFLOT_MAX)
      TYPE(BIEF_MESH) , INTENT(INOUT) :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
      INTEGER NFLOT_ALL, NEWTAG
!
!-----------------------------------------------------------------------
!
      IF(LT.EQ.0) THEN
        NFLOT_ALL = NFLOT
        IF (NCSIZE.GT.1) NFLOT_ALL = P_SUM(NFLOT)
        DO I=1,500
          NEWTAG = NFLOT_ALL+I
          CALL ADD_PARTICLE(0.175D0,0.85D0,0.D0,NEWTAG,4,NFLOT,
     &                    NFLOT_MAX,XFLOT,YFLOT,YFLOT,TAGFLO,CLSFLO,
     &                    SHPFLO,SHPFLO,ELTFLO,ELTFLO,MESH,1,
     &                    0.D0,0.D0,0.D0,0.D0,0,0)
        END DO
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
