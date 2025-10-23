!> @brief COMPUTES THE TRACER FOR FINITE VOLUME SCHEME.
!!        TO COMPLETE.
!!
!! @param[in,out] F            VALUES OF F AT TIME N+1
!! @param[in]     FSCEXP       EXPLICIT SOURCE TERM FOR F
!! @param[in]     FXMAT        FLUXES (NON ASSEMBLED IN PARALLEL)
!! @param[in]     FXMATPAR     FLUXES (ASSEMBLED IN PARALLEL)
!! @param[in]     VOLU2D
!! @param[in]     UNSV2D       INVERSE OF INTEGRALS OF TEST FUNCTIONS
!! @param[in]     DDT          SUB TIME-STEP
!! @param[in]     FXBOR        FLUXES ON BOUNDARIES
!! @param[in]     FBOR         VALUES OF F AT THE PRESCRIBED BOUNDARIES
!! @param[in]     SMH          SOURCE TERM IN CONTINUITY EQUATION
!! @param[in]     YASMH        IF YES, SMH MUST BE TAKEN INTO ACCOUNT
!! @param[in,out] T1           BIEF_OBJ STRUCTURE USED AS WORK ARRAY
!! @param[in,out] T2           BIEF_OBJ STRUCTURE USED AS WORK ARRAY
!! @param[in,out] T4           BIEF_OBJ STRUCTURE USED AS WORK ARRAY
!! @param[in,out] T5           BIEF_OBJ STRUCTURE USED AS WORK ARRAY
!! @param[in,out] T7           BIEF_OBJ STRUCTURE USED AS WORK ARRAY
!! @param[in,out] T8           BIEF_OBJ STRUCTURE USED AS WORK ARRAY
!! @param[in,out] MESH         MESH STRUCTURE
!! @param[in]     LIMTRA       TECHNICAL BOUNDARY CONDITIONS FOR TRACERS
!! @param[in]     KDIR         CONVENTION FOR DIRICHLET POINT
!! @param[in]     KDDL         CONVENTION FOR DEGREE OF FREEDOM
!! @param[in]     OPTSOU       TYPE OF SOURCES
!!                             1: NORMAL
!!                             2: DIRAC
!! @param[in]     IOPT2        0 : UCONV OBEYS CONTINUITY EQUATION
!!                             1 : UCONV DOES NOT OBEY CONTINUITY EQUATION
!! @param[in,out] FLBORTRA     FLUX OF TRACER AT THE BOUNDARIES
!! @param[in]     MSK          IF YES, MASKING OF DRY ELEMENTS
!! @param[in]     DT           TIME-STEP
!! @param[in]     RAIN         IF YES: RAIN OR EVAPORATION
!! @param[in]     PLUIE        RAIN OR EVAPORATION IN M/S, IN BIEF_OBJ STRUCTURE
!! @param[in]     TRAIN        VALUE OF TRACER IN RAIN
!! @param[in,out] MASSOU       MASS ADDED BY SOURCE TERM
!! @param[in]     MASS_BALANCE IF YES, ALL TERMS FOR MASS BALANCE
!!                             WILL BE COMPUTED
      SUBROUTINE TRACVF
     &(F,FSCEXP,FXMAT,FXMATPAR,
     & VOLU2D,UNSV2D,DDT,FXBOR,FBOR,SMH,YASMH,
     & T1,T2,T4,T5,T7,T8,
     & MESH,LIMTRA,KDIR,KDDL,OPTSOU,IOPT2,FLBORTRA,MSK,DT,RAIN,PLUIE,
     & TRAIN,MASSOU,MASS_BALANCE)
!
      USE BIEF, EX_TRACVF => TRACVF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: KDIR,KDDL,OPTSOU,LIMTRA(*)
      INTEGER, INTENT(IN)             :: IOPT2
      DOUBLE PRECISION, INTENT(IN)    :: DDT,DT,TRAIN
      DOUBLE PRECISION, INTENT(INOUT) :: MASSOU
      TYPE(BIEF_OBJ), INTENT(INOUT)   :: F,T1,T2,T4,T5,T7,T8,FLBORTRA
      TYPE(BIEF_OBJ), INTENT(IN)      :: SMH,FBOR,FSCEXP
      TYPE(BIEF_OBJ), INTENT(IN)      :: FXBOR,UNSV2D,VOLU2D,PLUIE
      DOUBLE PRECISION, INTENT(IN)    :: FXMAT(*),FXMATPAR(*)
      TYPE(BIEF_MESH), INTENT(INOUT)  :: MESH
      LOGICAL, INTENT(IN)             :: YASMH,MSK,RAIN,MASS_BALANCE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!-----------------------------------------------------------------------
!
      IF(IOPT2.EQ.0) THEN
!
!-----------------------------------------------------------------------
!
!     CASE WHERE THE ADVECTION FIELD SATISFIES THE CONTINUITY EQUATION
!     (THE DEPTH COULD BE COMPUTED BY INTERPOLATION IN TIME)
!
!     T4 WILL TAKE THE SUCCESSIVE VALUES OF F (INITIALISED IN CVTRVF)
!
      CALL TVF(F%R,T4%R,T5%R,FXMAT,FXMATPAR,VOLU2D%R,UNSV2D%R,DDT,
     &         FXBOR%R,T7%R,T8,FBOR%R,SMH%R,YASMH,FSCEXP%R,
     &         MESH%NSEG,MESH%NPOIN,MESH%NPTFR,
     &         MESH%GLOSEG%I,MESH%GLOSEG%DIM1,
     &         MESH%NBOR%I,LIMTRA,KDIR,KDDL,
     &         OPTSOU,T5%R,IOPT2,FLBORTRA%R,DDT/DT,MESH,RAIN,PLUIE%R,
     &         TRAIN,MASSOU,MASS_BALANCE)
!
!-----------------------------------------------------------------------
!
!     CASE WHERE THE ADVECTION FIELD DOES NOT SATISFY THE CONTINUITY EQUATION
!
      ELSEIF(IOPT2.EQ.1) THEN
!
!     T1 WILL TAKE THE SUCCESSIVE VALUES OF HN COMPUTED WITH CONTINUITY
!     T2 WILL TAKE THE SUCCESSIVE VALUES OF H COMPUTED WITH CONTINUITY
!     T4 WILL TAKE THE SUCCESSIVE VALUES OF F
!     T5 WILL TAKE THE SUCCESSIVE VALUES OF TRUE DEPTH
!
!     H2 DEPTH BY CONTINUITY EQUATION
!
      CALL HVF(T2%R,T1%R,FXMAT,UNSV2D%R,DDT,T7%R,SMH%R,
     &         YASMH,MESH%NSEG,MESH%NPOIN,MESH%NPTFR,
     &         MESH%GLOSEG%I,MESH%GLOSEG%DIM1,MESH%NBOR%I,OPTSOU,
     &         T8,MESH,MSK,RAIN,PLUIE%R)
!
      CALL TVF(F%R,T4%R,T2%R,FXMAT,FXMATPAR,VOLU2D%R,UNSV2D%R,DDT,
     &         FXBOR%R,T7%R,T8,FBOR%R,SMH%R,YASMH,FSCEXP%R,
     &         MESH%NSEG,MESH%NPOIN,MESH%NPTFR,
     &         MESH%GLOSEG%I,MESH%GLOSEG%DIM1,
     &         MESH%NBOR%I,LIMTRA,KDIR,KDDL,
     &         OPTSOU,T5%R,IOPT2,FLBORTRA%R,DDT/DT,MESH,RAIN,PLUIE%R,
     &         TRAIN,MASSOU,MASS_BALANCE)
!
!-----------------------------------------------------------------------
!
      ELSE
        WRITE(LU,*) 'TRACVF: UNKNOWN OPTION'
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END

