!> @brief
!!
!! @param[in,out] IFABOR3D ARRAY OF ELEMENT ADJACENT TO EDGES (3D)
!! @param[in,out] MASKEL   MASKING OF ELEMENTS
!!                         =1. : NORMAL   =0. : MASKED ELEMENT
!! @param[in,out] MASKPT   MASKING PER POINT.
!!                         =1. : NORMAL   =0. : MASKED
!! @param[in,out] MASKBR   3D MASK ON LATERAL BOUNDARIES
!! @param[in]     X        COORDINATE
!! @param[in]     Y        COORDINATE
!! @param[in]     ZF       ELEVATION OF BOTTOM
!! @param[in]     ZFE      ELEVATION OF BOTTOM PER ELEMENT
!! @param[in]     H        WATER DEPTH
!! @param[in]     HMIN     ACCEPTABLE MINIMUM VALUE OF DEPTH
!! @param[in]     AT       TIME OF TIME STEP
!! @param[in]     LT       CURRENT TIME STEP NUMBER
!! @param[in,out] ITRA01   WORK ARRAY OF INTEGERS
!! @param[in]     NELBO3   ELEMENTS OF THE BORDER
!! @param[in]     NELMA2   MAXIMUM NUMBER OF ELEMENTS IN 2D
!! @param[in]     NELEM2   NUMBER OF ELEMENTS IN 2D
!! @param[in]     NPOIN2   NUMBER OF POINTS IN 2D
!! @param[in]     NELEB2D  NUMBER OF BOUNDARY ELEMENTS IN 2D
!! @param[in]     NPLAN    NUMBER OF PLANES IN THE 3D MESH OF PRISMS
!! @param[in]     NETAGE   NPLAN - 1
!! @param[in]     IELM3    3D DISCRETISATION TYPE
!! @param[in,out] MESH2D   2D MESH
!! @param[in]     MSKUSE   MASKING OF ELEMENTS BY USER
!! @param[in]     MSKOBS   MASKING OF ELEMENTS BY OBSTACLES
      SUBROUTINE MASK3D
     &(IFABOR3D,MASKEL,MASKPT,MASKBR,X,Y,ZF,ZFE,H,
     & HMIN,AT,LT,ITRA01,NELBO3,NELMA2,NELEM2,NPOIN2,NELEB2D,
     & NPLAN,NETAGE,IELM3,MESH2D,MSKUSE,MSKOBS)
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE OBSTACLES, ONLY : GET_OBS_BLOCKAGE
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NELEM2, NPOIN2, NETAGE, NPLAN
      INTEGER, INTENT(IN)             :: NELMA2, NELEB2D
      INTEGER, INTENT(INOUT)          :: IFABOR3D(NELEM2,5,NETAGE)
      DOUBLE PRECISION, INTENT(INOUT) :: MASKEL(NELEM2,NETAGE)
      DOUBLE PRECISION, INTENT(INOUT) :: MASKBR(NELEB2D,NETAGE)
      DOUBLE PRECISION, INTENT(IN)    :: X(NPOIN2), Y(NPOIN2)
      DOUBLE PRECISION, INTENT(IN)    :: ZF(NPOIN2), H(NPOIN2)
      DOUBLE PRECISION, INTENT(IN)    :: ZFE(NELEM2)
      INTEGER, INTENT(IN)             :: NELBO3(NELEB2D,NETAGE)
      INTEGER, INTENT(INOUT)          :: ITRA01(NELEM2)
      INTEGER, INTENT(IN)             :: LT, IELM3
      DOUBLE PRECISION, INTENT(IN)    :: HMIN, AT
      TYPE(BIEF_MESH), INTENT(INOUT)  :: MESH2D
      TYPE(BIEF_OBJ) , INTENT(INOUT)  :: MASKPT
      LOGICAL, INTENT(IN)             :: MSKUSE,MSKOBS
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM2,IETAGE,IADR,IPLAN
!
!***********************************************************************
!
! INITIALISES MASKEL IF MASK!
!  MASKS TIDAL FLATS (MASKBD)
!  MASKS A USER-DEFINED AREA (MASKOB)
!  FILLS IN MASKPT (MASKTO)
!=======================================================================
!
      CALL OV('X=C     ', X=MASKEL, C=1.D0, DIM1=NELEM2)
!
      CALL MASKBD(MASKEL,ZFE,ZF,H,HMIN,MESH2D%IKLE%I,MESH2D%IFABOR%I,
     &            ITRA01,NELEM2,NPOIN2)
!
      IF(MSKUSE) THEN
        CALL MASKOB(MASKEL,X,Y,MESH2D%IKLE%I,
     &              NELEM2,NELMA2,NPOIN2,AT,LT)
      ENDIF
      IF(MSKOBS) THEN
        CALL GET_OBS_BLOCKAGE( MASKEL,NELEM2,AT,LT )
      ENDIF
!
      CALL MASKTO(MASKEL,MASKPT,IFABOR3D,MESH2D%IKLE%I,
     &            MESH2D%IFABOR%I,MESH2D%ELTSEG%I,MESH2D%NSEG,
     &            NELEM2,IELM3,MESH2D)
!
!=======================================================================
!     COPIES MASKEL ON HIGHER LEVELS
!=======================================================================
!
      IF(NETAGE.GE.2) THEN
        DO IETAGE = 2,NETAGE
          DO IELEM2 = 1,NELEM2
            MASKEL(IELEM2,IETAGE) = MASKEL(IELEM2,1)
          ENDDO
        ENDDO
      ENDIF
!
!=======================================================================
!     COPIES MASKPT ON HIGHER LEVELS
!=======================================================================
!
      DO IPLAN=2,NPLAN
        IADR=(IPLAN-1)*NPOIN2
        CALL OV('X=Y     ', X=MASKPT%R(IADR+1:IADR+NPOIN2),
     &                     Y=MASKPT%R, DIM1=NPOIN2)
      ENDDO
!
!=======================================================================
!     INITIALISES MASKBR
!=======================================================================
!
      CALL OV ('X=C     ', X=MASKBR, C=1.D0, DIM1=NELEB2D*NETAGE)
!
!     AND SETS IT WITH THE NEIGHBOURING MASKEL
!
      CALL OVBD ('X=Y     ',MASKBR,MASKEL,MASKEL,
     &           0.D0,NELBO3,NELEB2D*NETAGE)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
