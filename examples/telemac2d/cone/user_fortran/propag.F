!> @brief PROPAGATION - DIFFUSION - SOURCE TERMS STEP TO SOLVE
!!        THE SAINT-VENANT EQUATIONS.
!!
!! @details
!! BOUNDARY CONDITIONS:
!! ==>   NEUMANN CONDITION
!! * DIFFUSION   : NU DU/DN = AUBOR . U;
!!   TREATS THE DIFFUSION MATRIX DIRECTLY
!! * PROPAGATION : THE BOUNDARY TERMS ARE TREATED IN
!!   THE SECOND MEMBERS (IMPLICIT)
!!   ==>   DIRICHLET CONDITION
!! * DIFFUSION, PROPAGATION :
!!   TREATED USING MODIFIED EQUATIONS IN " PROCLI "
!!
!! @verbatim
!!      IN MATRIX FORM:
!!                   N+1          N+1          N+1
!!             AM1  H     +  BM1 U     +  BM2 V     =  CV1
!!            T     N+1           N+1
!!          -  CM1 H      +  AM2 U                  =  CV2
!!            T     N+1                        N+1
!!          -  CM2 H                   +  AM3 V     =  CV3
!! @endverbatim
!!
!! @note
!! - BM* REPRESENT DIVERGENCE MATRICES;
!! - BM1: DERIVATION RELATIVE TO X;
!! - BM2: DERIVATION RELATIVE TO Y.
!!
!! @note
!! THE TRANSPOSE OF MATRICES BM* IS EQUAL TO THE OPPOSITE
!! OF GRADIENT. SOME SIGNS ARE THEREFORE OPPOSITE IN
!! THE EQUATIONS OF SPEED.
!!
!! @note
!! THE LAPLACIAN MATRIX (TM1) HAS BEEN INTEGRATED IN PART.
!! THE SIGN IS THEREFORE OPPOSITE IN THE EQUATIONS OF
!! SPEED.
!!
!! @param[in,out] U
!! @param[in,out] V
!! @param[in,out] H
!! @param[in]     UCONV       X-COMPONENT OF ADVECTION VELOCITY FIELD
!! @param[in]     VCONV       Y-COMPONENT OF ADVECTION VELOCITY FIELD
!! @param[in]     CONVV       ARRAY OF LOGICAL GIVING THE VARIABLES TO BE
!!                            ADVECTED
!!                            CONVV(1):U,V CONVV(2):H
!! @param[in]     H0          REFERENCE DEPTH
!! @param[in]     PATMOS      ATMOSPHERIC PRESSURE
!! @param[in]     ATMOS       IF YES, ATMOSPHERIC PRESSURE IN PATMOS
!! @param[in]     HPROP       PROPAGATION DEPTH
!! @param[in]     UN          X-COMPONENT OF VELOCITY AT TIME T(N)
!! @param[in]     VN          Y-COMPONENT OF VELOCITY AT TIME T(N)
!! @param[in]     HN          DEPTH AT TIME T(N)
!! @param[in]     UTILD       VELOCITY U IF ADVECTED BY CHARACTERISTICS
!! @param[in]     VTILD       VELOCITY V IF ADVECTED BY CHARACTERISTICS
!! @param[in,out] HTILD       DEPTH AFTER ADVECTION
!! @param[in,out] DH          H(N+1)-H(N)
!! @param[in,out] DU          U(N+1)-U(N)
!! @param[in,out] DV          V(N+1)-V(N)
!! @param[in,out] DHN         H(N)-H(N-1)
!! @param[in,out] VISC        VISCOSITY COEFFICIENTS ALONG X,Y AND Z
!!                            IF P0 : PER ELEMENT
!!                            IF P1 : PERR POINT
!! @param[in,out] VISC_S      WORK ARRAY FOR SAVING VISC
!! @param[in,out] FU          SOURCE TERMS ON VELOCITY U
!! @param[in,out] FV          SOURCE TERMS ON VELOCITY V
!! @param[in]     SMH         SOURCE TERM IN CONTINUITY EQUATION
!! @param[in,out] MESH        MESH STRUCTURE
!! @param[in]     ZF          ELEVATION OF BOTTOM
!! @param[in,out] AM1         MATRIX APPLYING TO H
!! @param[in,out] AM2         MATRIX APPLYING TO U
!! @param[in,out] AM3         MATRIX APPLYING TO V
!! @param[in,out] BM1
!! @param[in,out] BM2         MATRIX
!! @param[in,out] CM1         MATRIX
!! @param[in,out] CM2         MATRIX
!! @param[in,out] TM1         MATRIX
!! @param[in,out] A23         MATRIX
!! @param[in,out] A32         MATRIX
!! @param[in,out] MBOR        BOUNDARY MATRIX
!! @param[in,out] CV1         RIGHT-HAND SIDE OF LINEAR SYSTEM
!! @param[in,out] CV2         RIGHT-HAND SIDE OF LINEAR SYSTEM
!! @param[in,out] CV3         RIGHT-HAND SIDE OF LINEAR SYSTEM
!! @param[in,out] UBOR        PRESCRIBED BOUNDARY CONDITION ON VELOCITY U
!! @param[in,out] VBOR        CONDITIONS AUX LIMITES SUR V
!! @param[in,out] AUBOR       LAW OF FRICTION ON BOUNDARIES
!!                            NUT*DU/DN=AUBOR*U+BUBOR
!! @param[in,out] HBOR        PRESCRIBED BOUNDARY CONDITION ON DEPTH
!! @param[in,out] DIRBOR      BLOCK WITH DIRICHLET BOUNDARY CONDITIONS
!! @param[in,out] TE1         WORK BIEF_OBJ STRUCTURE FOR ELEMENTS
!! @param[in,out] TE2         WORK BIEF_OBJ STRUCTURE FOR ELEMENTS
!! @param[in,out] TE3         WORK BIEF_OBJ STRUCTURE FOR ELEMENTS
!! @param[in,out] TE4         WORK BIEF_OBJ STRUCTURE FOR ELEMENTS
!! @param[in,out] TE5         WORK BIEF_OBJ STRUCTURE FOR ELEMENTS
!! @param[in,out] T1          WORK BIEF_OBJ STRUCTURE
!! @param[in,out] T2          WORK BIEF_OBJ STRUCTURE
!! @param[in,out] T3          WORK BIEF_OBJ STRUCTURE
!! @param[in,out] T4          WORK BIEF_OBJ STRUCTURE
!! @param[in,out] T5          WORK BIEF_OBJ STRUCTURE
!! @param[in,out] T6          WORK BIEF_OBJ STRUCTURE
!! @param[in,out] T8          WORK BIEF_OBJ STRUCTURE
!! @param[in,out] LIMPRO      BOUNDARY CONDITIONS FOR H, U V PER POINTS
!!                            AND SEGMENTS
!! @param[in,out] MASK        BLOCK OF MASKS FOR SEGMENTS :
!!                            MASK(MSK1): 1. IF KDIR ON U 0. ELSE
!!                            MASK(MSK2): 1. IF KDIR ON V 0. ELSE
!!                            MASK(MSK3): 1. IF KDDL ON U 0. ELSE
!!                            MASK(MSK4): 1. IF KDDL ON V 0. ELSE
!!                            MASK(MSK6): 1. IF KNEU ON V 0. ELSE
!!                            MASK(MSK7): 1. IF KOND 0. ELSE
!!                            MASK(MSK9): 1. IF KDIR ON H (POINT)
!! @param[in]     GRAV        GRAVITY
!! @param[in]     ROEAU       WATER DENSITY
!! @param[in]     CF          ADIMENSIONAL FRICTION COEFFICIENT
!! @param[in]     DIFVIT      IF YES, DIFFUSION OF VELOCITY
!! @param[in]     IORDRH      ORDER OF INITIAL GUESS OF H
!! @param[in]     IORDRU      ORDER OF INITIAL GUESS OF U
!! @param[in]     LT          ITERATION NUMBER
!! @param[in]     DT          TIME STEP
!! @param[in]     TETAH       IMPLICITATION OF H IN U EQUATION
!! @param[in]     TETAU       IMPLICITATION OF U AND
!! @param[in]     TETAD       IMPLICITATION ON DIFFUSION
!! @param[in]     AGGLOH      KEYWORD: 'MASS-LUMPING ON H'
!! @param[in]     AGGLOU      KEYWORD: 'MASS-LUMPING ON VELOCITY'
!! @param[in]     KDIR        CONVENTION FOR DIRICHLET POINT
!! @param[in]     INFOGR      IF YES, INFORMATION ON GRADIENT
!! @param[in]     KFROT       KEYWORD: 'LAW OF BOTTOM FRICTION'
!! @param[in]     ICONVF      TYPE OF ADVECTION: 4 INTEGERS
!!                            ICONVF(1) : U AND V
!!                            ICONVF(2) : H (MANDATORY VALUE = 5)
!!                            ICONVF(3) : TRACERS
!!                            ICONVF(4) : K AND EPSILON
!! @param[in]     ISOUSI      NUMBER OF SUB-ITERATION IN THE TIME-STEP
!! @param[in]     BILMAS      LOGICAL TRIGGERING A MASS BALANCE INFORMATION
!! @param[in,out] MASSES      MASS OF WATER ADDED BY SOURCE TERM
!! @param[in,out] MASS_RAIN   MASS ADDED BY RAIN OR EVAPORATION
!! @param[in]     YASMH       IF YES, SMH TAKEN INTO ACCOUNT
!! @param[in]     OPTBAN      KEYWORD: 'OPTION FOR THE TREATMENT OF TIDAL FLATS'
!! @param[in]     CORCON      CONTINUITY CORRECTION ON POINTS WITH
!!                            IMPOSED DEPTH (COMPATIBLE FLUX IS COMPUTED)
!! @param[in]     OPTSUP      KEYWORD: 'SUPG OPTION'
!! @param[in]     MSK         IF YES, THERE IS MASKED ELEMENTS
!! @param[in]     MASKEL      MASKING OF ELEMENTS
!!                            =1. : NORMAL   =0. : MASKED ELEMENT
!! @param[in]     MASKPT      MASKING PER POINT
!!                            =1. : NORMAL   =0. : MASKED
!! @param[in,out] RO          WATER DENSITY IF VARIABLE
!! @param[in]     ROVAR       IF YES, VARIABLE WATER DENSITY
!! @param[in,out] MAT         BLOCK OF MATRICES
!! @param[in,out] RHS         BLOCK OF PRIVATE BIEF_OBJ STRUCTURES
!! @param[in,out] UNK         BLOCK OF UNKNOWNS
!! @param[in,out] TB          BLOCK WITH T1,T2,...
!! @param[in]     S           VOID STRUCTURE
!! @param[in]     PRECCU      KEYWORD: 'C-U PRECONDITIONING'
!! @param[in]     SOLSYS      KEYWORD: 'TREATMENT OF THE LINEAR SYSTEM'
!! @param[in]     OPDVIT      OPTION FOR DIFFUSION OF VELOCITIES
!! @param[in]     OPTSOU      KEYWORD: 'TYPE OF SOURCES'
!! @param[in]     NFRLIQ      NUMBER OF LIQUID BOUNDARIES
!! @param[in,out] SLVPRO      SOLVER STRUCTURE FOR PROPAGATION
!! @param[in]     EQUA        KEYWORD: 'EQUATIONS'
!! @param[in]     VERTIC      IF YES, THERE ARE VERTICAL STRUCTURES
!! @param[in]     ADJO        IF YES : ADJOINT MODE
!! @param[in,out] ZFLATS      ELEVATION OF BOTTOM, MODIFIED FOR TIDAL FLATS
!! @param[in]     TETAZCOMP
!! @param[in,out] UDEL        COMPATIBLE X-COMPONENT OF ADVECTION VELOCITY FIELD
!! @param[in,out] VDEL        COMPATIBLE Y-COMPONENT OF ADVECTION VELOCITY FIELD
!! @param[in,out] DM1         THE PIECE-WISE CONSTANT PART OF ADVECTION FIELD
!!                            IS DM1*GRAD(ZCONV), SEE SOLSYS.
!! @param[in,out] ZCONV       THE PIECE-WISE CONSTANT PART OF ADVECTION FIELD
!!                            IS DM1*GRAD(ZCONV), SEE SOLSYS.
!! @param[in,out] FLBOR       FLUXES AT BOUNDARY POINTS
!! @param[in,out] BM1S        MATRIX
!! @param[in,out] BM2S        MATRIX
!! @param[in,out] CV1S        RIGHT-HAND SIDE OF LINEAR SYSTEM
!! @param[in]     VOLU2D      INTEGRAL OF TEST FUNCTIONS, NOT ASSEMBLED IN PARALLEL
!! @param[in]     V2DPAR      INTEGRAL OF TEST FUNCTIONS, ASSEMBLED IN PARALLEL
!! @param[in]     UNSV2D      INVERSE OF INTEGRALS OF TEST FUNCTIONS
!! @param[in]     NDGA1       NDGA1%ADR(I)%I(NP) : BOUNDARY NUMBER OF POINT NP
!!                            OF WEIR I (side1)
!! @param[in]     NDGB1       NDGB1%ADR(I)%I(NP) : BOUNDARY NUMBER OF POINT NP
!!                            OF WEIR I (side2)
!! @param[in]     NWEIRS      NUMBER OF SINGULARITIES
!! @param[in]     NPSING      NUMBER OF POINTS FOR EVERY SINGULARITY
!! @param[in]     HFROT       KEYWORD: 'DEPTH IN FRICTION TERMS'
!! @param[in]     FLULIM      FLUX LIMITATION
!! @param[in]     YAFLULIM    IF, YES, FLULIM TAKEN INTO ACCOUNT
!! @param[in]     FLULIMEBE
!! @param[in]     YAFLULIMEBE
!! @param[in]     RAIN        IF YES, RAIN OR EVAPORATION
!! @param[in]     PLUIE       RAIN OR EVAPORATION IN M/S IN A BIEF_OBJ
!! @param[in]     MAXADV      MAXIMUM NUMBER OF ITERATIONS FOR ADVECTION SCHEMES
!! @param[in]     OPTADV_VI   OPTION FOR THE ADVECTION SCHEME OF VELOCITIES
!! @param[in]     IKLE        CONNECTIVITY TABLE
!! @param[in]     NELMAX      MAXIMUM NUMBER OF ELEMENTS
      SUBROUTINE PROPAG
     &(U,V,H,UCONV,VCONV,CONVV,H0,PATMOS,ATMOS,
     & HPROP,UN,VN,HN,UTILD,VTILD,HTILD,DH,DU,DV,DHN,VISC,VISC_S,FU,FV,
     & SMH,MESH,ZF,AM1,AM2,AM3,BM1,BM2,CM1,CM2,TM1,A23,A32,MBOR,
     & CV1,CV2,CV3,UBOR,VBOR,AUBOR,HBOR,DIRBOR,
     & TE1,TE2,TE3,TE4,TE5,T1,T2,T3,T4,T5,T6,T8,
     & LIMPRO,MASK,GRAV,ROEAU,CF,DIFVIT,IORDRH,IORDRU,LT,DT,
     & TETAH,TETAU,TETAD,
     & AGGLOH,AGGLOU,KDIR,INFOGR,KFROT,ICONVF,
     & ISOUSI,BILMAS,MASSES,MASS_RAIN,YASMH,OPTBAN,CORCON,
     & OPTSUP,MSK,MASKEL,MASKPT,RO,ROVAR,
     & MAT,RHS,UNK,TB,S,PRECCU,SOLSYS,OPDVIT,OPTSOU,
     & NFRLIQ,SLVPRO,EQUA,VERTIC,ADJO,ZFLATS,TETAZCOMP,UDEL,VDEL,DM1,
     & ZCONV,FLBOR,BM1S,BM2S,CV1S,VOLU2D,V2DPAR,UNSV2D,
     & NDGA1,NDGB1,NWEIRS,NPSING,HFROT,FLULIM,YAFLULIM,
     & FLULIMEBE,YAFLULIMEBE,RAIN,PLUIE,
     & MAXADV,OPTADV_VI,IKLE,NELMAX)
!
      USE BIEF
      USE DECLARATIONS_TELEMAC, ONLY : ADV_CAR,ADV_SUP,ADV_NSC,ADV_PSI,
     &                                 ADV_LPO,
     &                                 ADV_NSC_TF,ADV_PSI_TF,ADV_LPO_TF,
     &                                 KDDL
      USE DECLARATIONS_TELEMAC2D, ONLY : TYPSEUIL,IT1,IT2,TB2,NCO_DIST,
     &                                   NSP_DIST,OPT_HNEG
      USE DECLARATIONS_TELEMAC, ONLY : MODASS
!
      USE INTERFACE_TELEMAC2D, EX_PROPAG => PROPAG
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL, ONLY : P_SUM
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: LT,OPTSUP(4),KDIR,KFROT,ICONVF(4),NWEIRS
      INTEGER, INTENT(IN) :: NELMAX
      INTEGER, INTENT(IN) :: IORDRH,IORDRU,ISOUSI,OPTBAN,OPTSOU,SOLSYS
      INTEGER, INTENT(IN) :: OPDVIT,NFRLIQ,HFROT,MAXADV,OPTADV_VI
      INTEGER, INTENT(IN) :: IKLE(NELMAX,3)
      DOUBLE PRECISION, INTENT(IN)    :: TETAU,TETAD,TETAH,AGGLOH,AGGLOU
      DOUBLE PRECISION, INTENT(IN)    :: DT,GRAV,ROEAU
      DOUBLE PRECISION, INTENT(IN)    :: TETAZCOMP
      DOUBLE PRECISION, INTENT(INOUT) :: MASSES,MASS_RAIN
      LOGICAL, INTENT(IN) :: BILMAS,ATMOS,DIFVIT,INFOGR,CONVV(4),MSK
      LOGICAL, INTENT(IN) :: YASMH,ROVAR,PRECCU,VERTIC,ADJO,CORCON
      LOGICAL, INTENT(IN) :: YAFLULIM,RAIN,YAFLULIMEBE
      TYPE(SLVCFG), INTENT(INOUT)     :: SLVPRO
      CHARACTER(LEN=20),  INTENT(IN)  :: EQUA
!
!  STRUCTURES OF VECTORS
!
      TYPE(BIEF_OBJ), INTENT(IN)    :: NPSING,NDGA1,NDGB1,FLULIMEBE
      TYPE(BIEF_OBJ), INTENT(IN)    :: UCONV,VCONV,SMH,UN,VN,HN
      TYPE(BIEF_OBJ), INTENT(IN)    :: VOLU2D,V2DPAR,UNSV2D,FLULIM
      TYPE(BIEF_OBJ), INTENT(INOUT) :: RO,UDEL,VDEL,DM1,ZCONV,FLBOR
      TYPE(BIEF_OBJ), INTENT(IN)    :: UTILD,VTILD,PATMOS,CF
      TYPE(BIEF_OBJ), INTENT(INOUT) :: U,V,H,CV1,CV2,CV3,DH,DHN
      TYPE(BIEF_OBJ), INTENT(INOUT) :: CV1S
      TYPE(BIEF_OBJ), INTENT(INOUT) :: DU,DV,FU,FV,VISC,VISC_S,HTILD
      TYPE(BIEF_OBJ), INTENT(INOUT) :: UBOR,VBOR,HBOR,AUBOR,LIMPRO
      TYPE(BIEF_OBJ), INTENT(IN)    :: MASKEL,MASKPT,ZF,PLUIE
      TYPE(BIEF_OBJ), INTENT(IN)    :: HPROP,H0
!
!     TE : BY ELEMENT               TE4,TE5 ONLY IF OPTBAN=3
      TYPE(BIEF_OBJ), INTENT(INOUT) :: TE1,TE2,TE3,TE4,TE5,ZFLATS
!     T  : BY POINT
      TYPE(BIEF_OBJ), INTENT(INOUT) :: T1,T2,T3,T4,T5,T6,T8
!     DUMMY STRUCTURE
      TYPE(BIEF_OBJ), INTENT(IN)    :: S
!
!-----------------------------------------------------------------------
!
!  STRUCTURES OF MATRICES
!
      TYPE(BIEF_OBJ), INTENT(INOUT) :: AM1,AM2,AM3,BM1,BM2,CM1,CM2,TM1
      TYPE(BIEF_OBJ), INTENT(INOUT) :: A23,A32,MBOR,BM1S,BM2S
!
!-----------------------------------------------------------------------
!
!  STRUCTURES OF BLOCKS
!
      TYPE(BIEF_OBJ), INTENT(INOUT) :: MASK,MAT,RHS,UNK,TB,DIRBOR
!
!-----------------------------------------------------------------------
!
!  STRUCTURE OF MESH
!
      TYPE(BIEF_MESH), INTENT(INOUT) :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
!
!-----------------------------------------------------------------------
!
      CALL OS('X=Y     ',X=UDEL,Y=U)
      CALL OS('X=Y     ',X=VDEL,Y=V)
      CALL OS('X=0     ',X=DM1)
      DO I=1,3*MESH%NELMAX
        ZCONV%R(I)=0.D0
      ENDDO
!
!     TO AVOID CALLING CORRECTION_DEPTH_2D
!
      OPT_HNEG=1
!
!-----------------------------------------------------------------------
!
      RETURN
      END
