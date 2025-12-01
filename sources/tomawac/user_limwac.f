!> @brief USER LIMIT SPECTRUM.
!!
!! @param[in,out] F        VARIANCE DENSITY DIRECTIONAL SPECTRUM
!! @param[in,out] FBOR     SPECTRAL VARIANCE DENSITY AT THE BOUNDARIES
!! @param[in]     NPTFR    NUMBER OF BOUNDARY POINTS
!! @param[in,out] NDIRE    NUMBER OF DIRECTIONS
!! @param[in,out] NF       NUMBER OF FREQUENCIES
!! @param[in]     NPOIN2   NUMBER OF POINTS IN 2D MESH
!! @param[in]     KENT     B.C.: A SPECTRUM IS PRESCRIBED AT THE BOUNDARY
!! @param[in]     PRIVE    USER WORK TABLE
!! @param[in]     NPRIV    NUMBER OF PRIVATE ARRAYS
!! @param[in]     IMP_FILE MESH FILE WITH THE IMPOSED SPECTRA
      SUBROUTINE USER_LIMWAC
     &(F     , FBOR  , NPTFR , NDIRE , NF    , NPOIN2,
     & KENT  , PRIVE , NPRIV , IMP_FILE)
!
      USE INTERFACE_TOMAWAC, EX_USER_LIMWAC => USER_LIMWAC
!     USE DECLARATIONS_TOMAWAC, ONLY : UV2D,VV2D,PROF,FB_CTE,NPB,
!    &     LIMSPE, FPMAXL, FETCHL, SIGMAL, SIGMBL, GAMMAL, FPICL ,
!    &     HM0L  , APHILL, TETA1L, SPRE1L, TETA2L, SPRE2L, XLAMDL,
!    &     SPEULI, VENT  , VENSTA, GRAVIT, DEPTH , TETA  , FREQ  , X, Y,
!    &     SPEC  , FRA   , FRABL , AT    , LT    , DDC   , UV    , VV,
!    &     BOUNDARY_COLOUR,LIFBOR, NBOR, LUFO1, LUBI1, FMTBI1

      USE DECLARATIONS_SPECIAL
      USE BND_SPECTRA
      USE BIEF_DEF, ONLY : BIEF_FILE
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-
!
      INTEGER, INTENT(IN)            :: NPTFR,NDIRE,NF,NPOIN2,NPRIV
      INTEGER, INTENT(IN)            :: KENT
      DOUBLE PRECISION, INTENT(IN)   :: PRIVE(NPOIN2,NPRIV)
      TYPE(BIEF_FILE), INTENT(IN)    :: IMP_FILE
      DOUBLE PRECISION, INTENT(INOUT):: F(NPOIN2,NDIRE,NF)
      DOUBLE PRECISION, INTENT(INOUT):: FBOR(NPTFR,NDIRE,NF)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-
!
!
!-----------------------------------------------------------------------
!
      WRITE(LU,*) '*****  ERROR LIMWAC  ******'
      WRITE(LU,*)
     &     ' YOU DID NOT MODIFY THE BOUNDARY SPECTRUM WHEREAS '
      WRITE(LU,*) ' YOU ASK FOR THAT '
      CALL PLANTE(1)
      STOP
      RETURN
      END
