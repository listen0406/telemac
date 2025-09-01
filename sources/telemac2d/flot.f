!> @brief DEPRECATED USER USER_FLOT INSTEAD KEPT FOR RETRO COMPATIBILITY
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
      SUBROUTINE FLOT
     &(XFLOT,YFLOT,NFLOT,NFLOT_MAX,X,Y,IKLE,NELEM,NELMAX,NPOIN,
     & TAGFLO,CLSFLO,SHPFLO,ELTFLO,MESH,LT,NIT,AT)
!
      USE BIEF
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
      ! USER FUNCTION
      CALL USER_FLOT
     &(XFLOT,YFLOT,NFLOT,NFLOT_MAX,X,Y,IKLE,NELEM,NELMAX,NPOIN,
     & TAGFLO,CLSFLO,SHPFLO,ELTFLO,MESH,LT,NIT,AT)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
