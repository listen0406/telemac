!> @brief GENERATES A RESULT FILE THAT REPRESENTS GRAPHICALLY
!!        THE MUD BED EVOLUTION.
!!
!! @param[in]     S3D_IVIDE  VOID RATIO
!!                           (S3D_GIBSONMODEL ONLY)
!! @param[in]     S3D_EPAI   THICKNESS OF SOLID BED LAYER
!! @param[in]     S3D_CONC   CONCENTRATION OF MUD BED LAYER
!!                           (ONLY FOR MULTILAYER MODEL)
!! @param[in]     S3D_TEMP   TIME COUNTER FOR CONSOLIDATION MODEL
!! @param[in]     S3D_HDEP   THICKNESS OF FRESH DEPOSIT (FLUID MUD LAYER)
!! @param[in]     PDEPOT     PROBABILITY OF DEPOSITION
!! @param[in]     S3D_FLUER  EROSION FLUX
!! @param[in]     ZR         RIGID BED LEVEL
!! @param[in]     ZF         BOTTOM LEVEL
!! @param[in]     TA         SUSPENDED SEDIMENT CONCENTRATION (G/L)
!!                           (MULTILAYER MODEL ONLY)
!! @param[in]     WC         SETTLING VELOCITY (M/S)
!! @param[in]     X          COORDINATES OF 2D MESH
!! @param[in]     Y          COORDINATES OF 2D MESH
!! @param[in]     NPOIN2     NUMBER OF POINTS IN 2D
!! @param[in]     NPOIN3     NUMBER OF POINTS IN 3D
!! @param[in]     S3D_NPFMAX MAXIMUM NUMBER OF HORIZONTAL PLANES
!!                           WITHIN THE MUD BED (S3D_GIBSONMODEL)
!! @param[in]     S3D_NCOUCH NUMBER OF BED LAYERS
!!                           (MULTILAYER CONSOLIDATION MODEL)
!! @param[in]     NPF        NUMBER OF POINTS WITHIN THE BED ALONG THE VERTICAL
!! @param[in]     LT         NUMBER OF TIME STEP
!! @param[in]     S3D_RHOS   SEDIMENT DENSITY
!! @param[in]     S3D_CFMAX  CONCENTRATION (G/L) OF CONSOLIDATED MUD
!! @param[in]     S3D_CFDEP  CONCENTRATION (G/L) OF FRESH DEPOSIT
!! @param[in]     S3D_EPAI0  REFERENCE THICKNESS
!!                           FOR NEW GRID POINTS GENERATION
!! @param[in]     S3D_TASSE  LOGICAL FOR MULTILAYER CONSOLIDATION MODEL
!! @param[in]     S3D_GIBSON LOGICAL FOR S3D_GIBSONMODEL
!! @param[in,out] PRIVE      PRIVATE ARRAYS FOR USERS
!! @param[in]     LISPRD     TIME STEP FOR GRAPHICAL PRINTOUTS
      SUBROUTINE USER_IMPSED
     &(S3D_IVIDE, S3D_EPAI, S3D_CONC, S3D_TEMP, S3D_HDEP, PDEPOT,
     & S3D_FLUER, ZR    , ZF    , TA    , WC    , X     ,
     & Y     , NPOIN2, NPOIN3, S3D_NPFMAX, S3D_NCOUCH, NPF   ,
     & LT    , S3D_RHOS, S3D_CFMAX, S3D_CFDEP, S3D_EPAI0,
     & S3D_TASSE, S3D_GIBSON, PRIVE , LISPRD)
!
      USE BIEF
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPOIN2,NPOIN3,S3D_NPFMAX,S3D_NCOUCH,LT
      INTEGER, INTENT(IN) :: LISPRD
!
      DOUBLE PRECISION, INTENT(IN)  :: S3D_EPAI(S3D_NCOUCH,NPOIN2)
      DOUBLE PRECISION, INTENT(IN)  :: S3D_IVIDE(S3D_NPFMAX,NPOIN2)
      DOUBLE PRECISION, INTENT(IN)  :: S3D_HDEP(NPOIN2) , PDEPOT(NPOIN2)
      DOUBLE PRECISION, INTENT(IN)  :: S3D_FLUER(NPOIN2)
      DOUBLE PRECISION, INTENT(IN)  :: S3D_CONC(S3D_NCOUCH)
      DOUBLE PRECISION, INTENT(IN)  :: S3D_TEMP(*)
      DOUBLE PRECISION, INTENT(IN)  :: ZR(NPOIN2), ZF(NPOIN2)
      DOUBLE PRECISION, INTENT(IN)  :: TA(NPOIN3)
      DOUBLE PRECISION, INTENT(IN)  :: WC(NPOIN3)
      DOUBLE PRECISION, INTENT(IN)  :: X(NPOIN3), Y(NPOIN3)
      TYPE(BIEF_OBJ), INTENT(INOUT) :: PRIVE
!
      DOUBLE PRECISION, INTENT(IN)  :: S3D_RHOS,S3D_CFMAX,S3D_CFDEP
      DOUBLE PRECISION, INTENT(IN)  :: S3D_EPAI0
!
      INTEGER, INTENT(IN) :: NPF(NPOIN2)
!
      LOGICAL, INTENT(IN) :: S3D_TASSE, S3D_GIBSON
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTRINSIC MOD
!
!-----------------------------------------------------------------------
!
!
!      PRINTOUTS SPECIFIED BY USER
!
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE
