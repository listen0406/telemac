!> @brief MODIFIES THE BOTTOM TOPOGRAPHY.
!!        STANDARD ACTION: SMOOTHES THE BOTTOM ELEVATION.
!!        (KEYWORD:  'NUMBER OF BOTTOM SMOOTHINGS')
!!
!! @note EQUIVALENT TO CORFON (BIEF LIBRARY), EXCEPT THAT THIS
!!       SUBROUTINE DISTINGUISHES DATA FROM STRUCTURES.
!!
!! @param[in,out] SZF          STRUCTURE OF ZF
!! @param[in,out] ST1          STRUCTURE OF T1
!! @param[in,out] ST2          STRUCTURE OF T2
!! @param[in,out] ZF           ELEVATION OF BOTTOM
!! @param[in,out] T1           WORK ARRAY
!! @param[in,out] T2           WORK ARRAY
!! @param[in]     X            MESH COORDINATE
!! @param[in]     Y            MESH COORDINATE
!! @param[in,out] PRIVE        BLOCK OF PRIVATE ARRAYS FOR USER
!! @param[in]     NPOIN2       NUMBER OF 2D POINTS
!! @param[in]     LISFON       NUMBER OF SMOOTHINGS REQUIRED
!! @param[in]     LISFON_AFTER
!! @param[in]     MSK          IF YES, THERE ARE MASKED ELEMENTS
!! @param[in]     MASKEL       MASK OF ELEMENTS
!! @param[in,out] MATR2D       WORK MATRIX IN 2DH
!! @param[in,out] MESH2D       2D MESH
!! @param[in]     S            VOID STRUCTURE
      SUBROUTINE T3D_CORFON
     &(SZF, ST1, ST2, ZF, T1, T2, X, Y, PRIVE, NPOIN2,
     & LISFON, LISFON_AFTER, MSK, MASKEL, MATR2D, MESH2D, S)
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPOIN2, LISFON
      LOGICAL, INTENT(IN) :: LISFON_AFTER, MSK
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
      LOGICAL MAS
!
!-----------------------------------------------------------------------
!
!     USER FUNCTION CALLED BEFORE POTENTIAL BOTTOM SMOOTHINGS
!
      IF(LISFON_AFTER) THEN
        CALL USER_T3D_CORFON
     &  (SZF, ST1, ST2, ZF, T1, T2, X, Y, PRIVE, NPOIN2,
     &   LISFON, MSK, MASKEL, MATR2D, MESH2D, S)
      ENDIF
!
!     SMOOTHES THE BOTTOM ELEVATION
!
      IF(LISFON.GT.0) THEN
!
        MAS = .TRUE.
!
        CALL FILTER(SZF,MAS,ST1,ST2,MATR2D,'MATMAS          ',
     &              1.D0,S,S,S,S,S,S,MESH2D,MSK,MASKEL,LISFON)
      ENDIF
!
!-----------------------------------------------------------------------
!
!     USER FUNCTION CALLED AFTER POTENTIAL BOTTOM SMOOTHINGS
!
      IF(.NOT.LISFON_AFTER) THEN
        CALL USER_T3D_CORFON
     &  (SZF, ST1, ST2, ZF, T1, T2, X, Y, PRIVE, NPOIN2,
     &   LISFON, MSK, MASKEL, MATR2D, MESH2D, S)
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
