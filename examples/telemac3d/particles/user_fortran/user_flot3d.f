!> @brief This subroutine is called at every time step, and the user can
!!        add or remove particles as in the example given
!!
!! @param[in,out] XFLOT     ABSCISSAE OF FLOATING BODIES
!! @param[in,out] YFLOT     ORDINATES OF FLOATING BODIES
!! @param[in,out] ZFLOT     ELEVATIONS OF FLOATING BODIES
!! @param[in,out] NFLOT     NUMBER OF FLOATS
!! @param[in,out] NFLOT_MAX MAXIMUM NUMBER OF FLOATS
!! @param[in]     X         ABSCISSAE OF POINTS IN THE MESH
!! @param[in]     Y         ORDINATES OF POINTS IN THE MESH
!! @param[in]     Z         ELEVATIONS OF POINTS IN THE MESH
!! @param[in]     IKLE      CONNECTIVITY TABLE
!! @param[in]     NELEM     NUMBER OF ELEMENT
!! @param[in]     NELMAX    MAXIMUM NUMBER OF ELEMENTS
!! @param[in]     NPOIN     NUMBER OF POINTS IN THE MESH
!! @param[in]     NPLAN     NUMBER OF PLANES
!! @param[in,out] TAGFLO    TAG FOR EACH FLOAT
!! @param[in,out] CLSFLO    CLASS FOR EACH FLOAT
!! @param[in,out] SHPFLO    BARYCENTRIC COORDINATES OF FLOATS IN THEIR
!!                          ELEMENTS.
!! @param[in,out] SHZFLO    BARYCENTRIC COORDINATES OF FLOATS IN THEIR LEVEL
!! @param[in,out] ELTFLO    NUMBERS OF ELEMENTS WHERE ARE THE FLOATS
!! @param[in,out] ETAFLO    LEVELS WHERE ARE THE FLOATS
!! @param[in,out] MESH3D    3D MESH STRUCTURE
!! @param[in]     LT        CURRENT TIME STEP
!! @param[in]     NIT       NUMBER OF TIME STEPS
!! @param[in]     AT        TIME
      SUBROUTINE USER_FLOT3D
     &(XFLOT,YFLOT,ZFLOT,NFLOT,NFLOT_MAX,X,Y,Z,IKLE,NELEM,NELMAX,NPOIN,
     & NPLAN,TAGFLO,CLSFLO,SHPFLO,SHZFLO,ELTFLO,ETAFLO,MESH3D,LT,NIT,AT)
!
      USE BIEF
      USE STREAMLINE, ONLY : ADD_PARTICLE,DEL_PARTICLE
      USE INTERFACE_TELEMAC3D, EX_USER_FLOT3D => USER_FLOT3D
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NPOIN,NIT,NFLOT_MAX,LT,NPLAN
      INTEGER, INTENT(IN)             :: NELEM,NELMAX
      INTEGER, INTENT(IN)             :: IKLE(NELMAX,*)
      INTEGER, INTENT(INOUT)          :: NFLOT
      INTEGER, INTENT(INOUT)          :: TAGFLO(NFLOT_MAX)
      INTEGER, INTENT(INOUT)          :: CLSFLO(NFLOT_MAX)
      INTEGER, INTENT(INOUT)          :: ELTFLO(NFLOT_MAX)
      INTEGER, INTENT(INOUT)          :: ETAFLO(NFLOT_MAX)
      DOUBLE PRECISION, INTENT(IN)    :: X(NPOIN),Y(NPOIN),Z(NPOIN),AT
      DOUBLE PRECISION, INTENT(INOUT) :: XFLOT(NFLOT_MAX)
      DOUBLE PRECISION, INTENT(INOUT) :: YFLOT(NFLOT_MAX)
      DOUBLE PRECISION, INTENT(INOUT) :: ZFLOT(NFLOT_MAX)
      DOUBLE PRECISION, INTENT(INOUT) :: SHPFLO(3,NFLOT_MAX)
      DOUBLE PRECISION, INTENT(INOUT) :: SHZFLO(NFLOT_MAX)
      TYPE(BIEF_MESH) , INTENT(INOUT) :: MESH3D
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!-----------------------------------------------------------------------
!
      IF(LT.LE.600.AND.(10*(LT/10).EQ.LT.OR.LT.EQ.1)) THEN
        CALL ADD_PARTICLE(-220.D0,400.D0+LT/3.D0,259.D0+LT/100.D0,
     &                    LT,1,NFLOT,
     &                    NFLOT_MAX,XFLOT,YFLOT,ZFLOT,TAGFLO,CLSFLO,
     &                    SHPFLO,SHZFLO,ELTFLO,ETAFLO,MESH3D,NPLAN,
     &                    0.D0,0.D0,0.D0,0.D0,0,0)
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
