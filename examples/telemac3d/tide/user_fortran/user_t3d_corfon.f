!> @brief USER MODIFIES THE BOTTOM TOPOGRAPHY.
!!
!! @param[in,out] SZF    STRUCTURE OF ZF
!! @param[in,out] ST1    STRUCTURE OF T1
!! @param[in,out] ST2    STRUCTURE OF T2
!! @param[in,out] ZF     ELEVATION OF BOTTOM
!! @param[in,out] T1     WORK ARRAY
!! @param[in,out] T2     WORK ARRAY
!! @param[in]     X      MESH COORDINATE
!! @param[in]     Y      MESH COORDINATE
!! @param[in,out] PRIVE  BLOCK OF PRIVATE ARRAYS FOR USER
!! @param[in]     NPOIN2 NUMBER OF 2D POINTS
!! @param[in]     LISFON NUMBER OF SMOOTHINGS REQUIRED
!! @param[in]     MSK    IF YES, THERE ARE MASKED ELEMENTS
!! @param[in]     MASKEL MASK OF ELEMENTS
!! @param[in,out] MATR2D WORK MATRIX IN 2DH
!! @param[in,out] MESH2D 2D MESH
!! @param[in]     S      VOID STRUCTURE
      SUBROUTINE USER_T3D_CORFON
     &(SZF, ST1, ST2, ZF, T1, T2, X, Y, PRIVE, NPOIN2,
     & LISFON, MSK, MASKEL, MATR2D, MESH2D, S)
!
      USE BIEF
!
      USE DECLARATIONS_TELEMAC3D, ONLY: BOUNDARY_COLOUR
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPOIN2, LISFON
      LOGICAL, INTENT(IN) :: MSK
      TYPE (BIEF_OBJ), INTENT(INOUT) :: SZF, ST1, ST2
      DOUBLE PRECISION, DIMENSION(NPOIN2), INTENT(INOUT) :: ZF, T1, T2
      DOUBLE PRECISION, DIMENSION(NPOIN2), INTENT(IN) :: X,Y
      TYPE (BIEF_OBJ),  INTENT(INOUT) :: PRIVE
      TYPE (BIEF_OBJ),  INTENT(IN)    :: MASKEL
      TYPE (BIEF_OBJ),  INTENT(INOUT) :: MATR2D
      TYPE (BIEF_MESH), INTENT(INOUT) :: MESH2D
      TYPE (BIEF_OBJ),  INTENT(IN)    :: S
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
      INTEGER N,FIRST,LAST
!
!-----------------------------------------------------------------------
!
!  SUPPRESS TIDAL FLATS ON MARITIME BOUNDARIES
!  PARAMETERS FIRST AND LAST THAT MAY BE CHANGED!!!
!
      FIRST = 250
      LAST  = 339
!
      DO N=1,MESH2D%NPTFR
        I=BOUNDARY_COLOUR%I(N)
        IF(I.GE.FIRST.AND.I.LE.LAST) THEN
          ZF(MESH2D%NBOR%I(N)) = MIN(0.D0,ZF(MESH2D%NBOR%I(N)))
        ENDIF
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
