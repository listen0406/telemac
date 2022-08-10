!                    *********************
                     SUBROUTINE CVDF3D_BCT
!                    *********************
!
     &(FD,FC,FN,VISCF,SIGMAF,S0F,YAS0F,S1F,YAS1F,
     & FBORL,FBORF,FBORS,AFBORL,AFBORF,AFBORS,
     & BFBORL,BFBORF,BFBORS,LIFBOL,LIFBOF,LIFBOS,
     & U,V,W,UCONV,VCONV,WSCONV,FMIN,CLIMIN,FMAX,CLIMAX,
     & SCHCF,SCHDF,SLVDIF,TRBAF,INFOR,NEWDIF,CALFLU,
     & T2_01,T2_02,T2_03,
     & T3_01,T3_02,T3_03,T3_04,MESH3D,IKLE3,MASKEL,MTRA1,
     & W1,NPTFR3,MMURD,MURD_TF,VOLU,VOLUPAR,VOLUN,VOLUNPAR,
     & NBOR3,NPOIN3,NPOIN2,DT,MSK,NELEM2,NELEM3,
     & NPLAN,LV,IELM3,MSUPG,IELM2H,IELM2V,MDIFF,MTRA2,
     & INCHYD,MASKBR,MASKPT,SEM3D,YASEM3D,SVIDE,IT1,IT2,
     & TRAV3,MESH2D,MATR2H,H,OPTBAN,OPTDIF,TETAT,
     & YAWCC,WCC,AGGLOD,NSCE,SOURCES,FSCE,NUMLIQ,DIRFLU,NFRLIQ,
     & VOLUT,ZT,ZPROP,RAIN,PLUIE,PARAPLUIE,TRAIN,
     & SIGMAG,IPBOT)
!
!***********************************************************************
! TELEMAC3D   V6P3                                       13/07/2012
!***********************************************************************
!
!brief    SOLVES THE ADVECTION-DIFFUSION STEP FOR THE BCT'S SCHEME.
!+        THIS WAS BUILD AS A MODIFIED VERSION OF CVDF3D
!+        IT DIFFERENT FROM CVDF3D ONLY BECAUSE IT USES U,V,W INSTEAD
!+        OF THE FLUXES
!
!history  S.E.BOURBAN (HRW)
!+        13/07/2012
!+        V6P3
!+   Implementation of the BCT's scheme
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| AFBORF         |-->| LOGARITHMIC LAW FOR COMPONENT ON THE BOTTOM:
!|                |   |  NU*DF/DN = AFBORF*U + BFBORF
!| AFBORL         |-->| LOGARITHMIC LAW FOR COMPONENT ON THE
!|                |   | LATERAL BOUNDARIES:
!|                |   | NU*DF/DN = AFBORL*U + BFBORL
!| AFBORS         |-->| LOGARITHMIC LAW FOR COMPONENT AT THE SURFACE:
!|                |   | NU*DF/DN = AFBORS*U + BFBORS
!| AGGLOD         |-->| MASS-LUMPING IN DIFFUSION
!| BFBORF         |-->| LOGARITHMIC LAW FOR COMPONENT ON THE BOTTOM:
!|                |   |  NU*DF/DN = AFBORF*U + BFBORF
!| BFBORL         |-->| LOGARITHMIC LAW FOR COMPONENT ON THE
!|                |   | LATERAL BOUNDARIES:
!|                |   | NU*DF/DN = AFBORL*U + BFBORL
!| BFBORS         |-->| LOGARITHMIC LAW FOR COMPONENT AT THE SURFACE:
!|                |   | NU*DF/DN = AFBORS*U + BFBORS
!| CALFLU         |-->| INDICATE IF FLUX IS CALCULATED FOR BALANCE
!| CLIMAX         |-->| LOGICAL FOR CLIPPING (MAX VALUE)
!| CLIMIN         |-->| LOGICAL FOR CLIPPING (MIN VALUE)
!| DIRFLU         |-->| TREATMENT OF FLUXES AT THE BOUNDARIES
!| DT             |-->| TIME STEP
!| FBORF          |<->| DIRICHLET CONDITIONS ON F AT THE BOTTOM
!| FBORL          |<->| DIRICHLET CONDITIONS ON F ON LATERAL BOUNDARIES
!| FBORS          |<->| DIRICHLET CONDITIONS ON F AT THE SURFACE
!| FC             |<->| VARIABLE AFTER CONVECTION
!| FD             |<->| VARIABLE AFTER DIFFUSION
!| FLUXF          |<->| FLUX FOR F
!| FMAX           |-->| MAX CLIPPING VALUE
!| FMIN           |-->| MIN CLIPPING VALUE
!| FN             |<->| VARIABLE F AT TIME N
!| FSCE           |-->| SOURCE TERM OF F
!| H              |-->| WATER DEPTH AT TIME
!| IELM2H         |-->| DISCRETISATION TYPE FOR 2D HORIZONTAL MESH
!| IELM2V         |-->| DISCRETISATION TYPE FOR 2D VERTICAL MESH
!| IELM3          |-->| DISCRETISATION TYPE FOR 3D
!| IKLE3          |-->| GLOBAL 3D CONNECTIVITY
!| INCHYD         |-->| IF YES, HYDROSTATIC INCONSISTENCY FILTER
!| INFOR          |-->| INFORMATIONS FOR SOLVERS
!| IPBOT          |-->| PLANE NUMBER OF LAST CRUSHED PLANE (0 IF NONE)
!| IT1            |<->| BIEF_OBJ STRUCTURES FOR INTEGER ARRAYS
!| IT2            |<->| BIEF_OBJ STRUCTURES FOR INTEGER ARRAYS
!| LIFBOF         |<->| TYPE OF BOUNDARY CONDITIONS AT THE BOTTOM
!| LIFBOL         |<->| TYPE OF BOUNDARY CONDITIONS ON LATERAL BOUNDARIES
!| LIFBOS         |<->| TYPE OF BOUNDARY CONDITIONS AT THE SURFACE
!| LV             |-->| VECTOR LENGTH OF THE MACHINE
!| MASKBR         |-->| 3D MASK ON LATERAL BOUNDARIES
!| MASKEL         |-->| MASKING OF ELEMENTS
!|                |   | =1. : NORMAL   =0. : MASKED ELEMENT
!| MASKPT         |-->| MASKING PER POINT.
!|                |   | =1. : NORMAL   =0. : MASKED
!| MATR2H         |<->| WORK MATRIX 2DH
!| MDIFF          |<->| DIFFUSION MATRIX
!| MESH2D         |<->| 2D MESH
!| MESH3D         |<->| 3D MESH
!| MMURD          |<->| NON SYMMETRIC MURD MATRIX
!| MSK            |-->| IF YES, THERE IS MASKED ELEMENTS.
!| MSUPG          |<->| NON SYMMETRIC SUPG MATRIX
!| MTRA1          |<->| 3D WORK MATRIX
!| MTRA2          |<->| 3D WORK MATRIX
!| MURD_TF        |<->| MURD MATRIX FOR TIDAL FLAT
!| NBOR3          |-->| GLOBAL NUMBER OF 3D BOUNDARY POINTS
!| NELEM2         |-->| NUMBER OF ELEMENTS IN 2D
!| NELEM3         |-->| NUMBER OF ELEMENTS IN 3D
!| NEWDIF         |-->| RECALCULATE OR NOT DIFFUSION MATRIX
!| NFRLIQ         |-->| NUMBER OF LIQUID BOUNDARIES
!| NPLAN          |-->| NUMBER OF PLANES IN THE 3D MESH
!| NPOIN2         |-->| NUMBER OF 2D POINTS
!| NPOIN3         |-->| NUMBER OF 3D POINTS
!| NPTFR3         |-->| NUMBER OF LATERAL BOUNDARY POINTS IN 3D
!| NSCE           |-->| NUMBER OF GIVEN POINTS FOR SOURCES
!| NUMLIQ         |-->| LIQUID BOUNDARY NUMBER OF BOUNDARY POINTS
!| OPTBAN         |-->| OPTION FOR TIDAL FLATS, IF 1, FREE SURFACE
!|                |   | MODIFIED AND PIECE-WISE LINEAR
!| OPTDIF         |-->| OPTION FOR THE DIFFUSION
!| PARAPLUIE      |-->| RAIN IN M/S MULTIPLIED BY VOLU2D
!|                |   | (IN ASSEMBLED MODE IN PARALLEL)
!| PLUIE          |-->| RAIN IN M/S MULTIPLIED BY VOLU2D
!| RAIN           |-->| IF YES, THERE IS RAIN OR EVAPORATION
!| S0F            |<->| EXPLICIT SOURCE TERM (DIM=F/T)
!| S1F            |<->| IMPLICIT SOURCE TERM (DIM=1/T)
!| SCHCF          |-->| ADVECTION SCHEME OF F
!| SCHDF          |-->| DIFFUSION SCHEME OF F
!| SEM3D          |<->| SECOND MEMBERS (RIGHT HAND SIDE)
!|                |   | FOR THE LINEAR EQUATIONS 3D
!| SIGMAF         |-->| COEFFICIENT OF VISCOSITY REDUCTION
!| SIGMAG         |-->| LOGICAL FOR GENERALISED SIGMA TRANSFORMATION
!| SLVDIF         |-->| SOLVER FOR DIFFUSION OF VELOCITIES
!| SOURCES        |-->| RIGHT HAND SIDE OF CONTINUITY EQUATION WHEN SOURCES
!| SVIDE          |-->| VOID STRUCTURE
!| T2_01          |<->| BIEF_OBJ STRUCTURE FOR LOCAL WORK
!| T2_02          |<->| BIEF_OBJ STRUCTURE FOR LOCAL WORK
!| T2_03          |<->| BIEF_OBJ STRUCTURE FOR LOCAL WORK
!| T3_01          |<->| BIEF_OBJ STRUCTURE FOR LOCAL WORK
!| T3_02          |<->| BIEF_OBJ STRUCTURE FOR LOCAL WORK
!| T3_03          |<->| BIEF_OBJ STRUCTURE FOR LOCAL WORK
!| T3_04          |<->| BIEF_OBJ STRUCTURE FOR LOCAL WORK
!| TETADI         |<->| IMPLICITATION RATE FOR DIFFUSION
!| TRAIN          |-->| VALUE OF TRACER IN RAIN
!| TRAV3          |<->| BLOCK OF 3D BIEF_OBJ STRUCTURES (AT LEAST 10)
!| TRBAF          |-->| TREATMENT ON TIDAL FLATS FOR F
!| VISCF          |<->| VISCOSITY COEFFICIENTS
!|                |   | VISCF(*,1 OR 2) HORIZONTAL VISCOSITY
!|                |   | VISCF(*,3)      VERTICAL VISCOSITY
!| VOLU           |-->| VOLUME AROUND POINTS AT TIME N+1
!| VOLUN          |-->| VOLUME AROUND POINTS AT TIME N
!| VOLUNPAR       |-->| VOLUME AROUND POINTS AT TIME N, IN PARALLEL
!| VOLUPAR        |-->| VOLUME AROUND POINTS AT TIME N+1, IN PARALLEL
!| VOLUT          |<->| VOLUME AFTER SEMI-IMPLICITATION FOR TRACER
!| W1             |<->| WORK ARRAY (MATRICES COMPUTATION...)
!| WCC            |-->| VELOCITY (NEGATIVE IF SEDIMENT SETTLING VELOCITY)
!| YASEM3D        |-->| IF TRUE, RIGHT HAND SIDE HAS BEEN PARTLY
!|                |   | COMPUTED BEFORE CALLING DIFF3D
!| YAS0F          |-->| LOGICAL TO TAKE INTO ACCOUNT S0F TERM IN DIFF3D
!| YAS1F          |-->| LOGICAL TO TAKE INTO ACCOUNT S1F TERM IN DIFF3D
!| YAWCC          |-->| LOGICAL TO TAKE INTO ACCOUNT WCC FOR SEDIMENT
!| ZPROP          |-->| VERTICAL COORDINATES FOR PROPAGATION STEP
!| ZT             |<->| Z: DISTRIBUTION
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC3D, ONLY: DM1,GRAZCO,GRADZF,VOLU3D
!      USE INTERFACE_TELEMAC3D, EX_CVDF3D_BCT => CVDF3D_BCT
!
      IMPLICIT NONE
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ), INTENT(INOUT)   :: FD, FC, FN
      TYPE(BIEF_OBJ), INTENT(INOUT)   :: S1F, VISCF
      TYPE(BIEF_OBJ), TARGET, INTENT(INOUT)   :: S0F
      TYPE(BIEF_OBJ), INTENT(INOUT)   :: LIFBOL, LIFBOF, LIFBOS
      TYPE(BIEF_OBJ), INTENT(INOUT)   :: FBORL, FBORF, FBORS
      TYPE(BIEF_OBJ), INTENT(IN)      :: AFBORL, AFBORF, AFBORS
      TYPE(BIEF_OBJ), INTENT(IN)      :: BFBORL, BFBORF, BFBORS
      TYPE(BIEF_OBJ), INTENT(IN)      :: PLUIE,PARAPLUIE
      DOUBLE PRECISION, INTENT(IN)    :: SIGMAF,FMIN,FMAX,DT,TRAIN
      DOUBLE PRECISION, INTENT(IN)    :: AGGLOD
      DOUBLE PRECISION, INTENT(INOUT) :: TETAT
      INTEGER, INTENT(IN)             :: SCHCF,SCHDF,TRBAF,NPTFR3,NFRLIQ
      INTEGER, INTENT(IN)             :: NUMLIQ(*),DIRFLU(*)
      LOGICAL, INTENT(IN)             :: CLIMIN,CLIMAX,RAIN,YAS0F,YAS1F
      LOGICAL, INTENT(IN)             :: INFOR,NEWDIF,CALFLU,MSK,SIGMAG
      TYPE(SLVCFG)                    :: SLVDIF
      TYPE(BIEF_OBJ), INTENT(IN)      :: MASKEL,IKLE3
      TYPE(BIEF_OBJ), INTENT(IN)      :: U,V,W
      TYPE(BIEF_OBJ), INTENT(INOUT)   :: UCONV,VCONV,WSCONV
      TYPE(BIEF_OBJ), INTENT(IN)      :: NBOR3,WCC,SOURCES,ZPROP
      TYPE(BIEF_OBJ), INTENT(INOUT)   :: T3_01,T3_02,T3_03,T3_04,W1
      TYPE(BIEF_OBJ), INTENT(INOUT)   :: T2_01,T2_02,T2_03,ZT
      TYPE(BIEF_OBJ), TARGET, INTENT(INOUT) :: VOLUT
      TYPE(BIEF_MESH), INTENT(INOUT)  :: MESH3D
      INTEGER, INTENT(IN)             :: NPOIN3,NPOIN2
      INTEGER, INTENT(IN)             :: IPBOT(NPOIN2)
      INTEGER, INTENT(IN)             :: NPLAN,NELEM2,NELEM3,LV
      INTEGER, INTENT(IN)             :: OPTBAN,OPTDIF
      TYPE(BIEF_OBJ), INTENT(INOUT)   :: MMURD,MURD_TF,MTRA1
      TYPE(BIEF_OBJ), INTENT(IN)      :: VOLUN,VOLUNPAR,VOLUPAR
      TYPE(BIEF_OBJ), TARGET, INTENT(IN) :: VOLU
      LOGICAL, INTENT(IN)             :: INCHYD,YASEM3D,YAWCC
      TYPE(BIEF_OBJ), INTENT(IN)      :: MASKPT,MASKBR,H,SVIDE
      TYPE(BIEF_MESH), INTENT(INOUT)  :: MESH2D
      INTEGER, INTENT(IN)             :: IELM3,IELM2H,IELM2V,NSCE
      TYPE(BIEF_OBJ), INTENT(INOUT)   :: SEM3D,IT1,IT2,TRAV3,MTRA2
      TYPE(BIEF_OBJ), INTENT(INOUT)   :: MSUPG,MDIFF,MATR2H
      DOUBLE PRECISION, INTENT(IN)    :: FSCE(NSCE)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IP,K,NPTFR,IPTFR,IS,IPTFR2,I,IIS,PARA,DIM1X
      DOUBLE PRECISION, POINTER, DIMENSION(:) :: SAVEZ
      DOUBLE PRECISION STOFD
      CHARACTER(LEN=1) :: S0FTYPR
      TYPE(BIEF_OBJ), POINTER :: VOLUME,S0F2
!###x SEB @ HRW
      INTEGER IPOIN2,IPOIN3,IPOIN4,IPLAN
      INTEGER I1,I2,I3,I4
!###< SEB @ HRW
!
!     FUNCTIONS
!
      DOUBLE PRECISION P_DSUM,LAMBDA
      EXTERNAL         P_DSUM
!
      LOGICAL YADIRFLU,YASCE,VELOCITY,YARAIN
!
!###x SEB @ HRW: Implicitation factor for the BCT's scheme
! TODO: REPLACE BY USER KEYWORD OR EXISTING VARIABLE
      TETAT = 1.D0
!###< SEB @ HRW
!***********************************************************************
!
!     FOR DIMENSIONING XA AND XB IN MURD3D.
!
      DIM1X=BIEF_DIM2_EXT(IELM3,IELM3,1,'Q',MESH3D)
!
!     SAVING S0F%TYPR
!
      S0FTYPR=S0F%TYPR
!
!=======================================================================
!
!     A PRIORI CORRECTION OF FN FOR REAL ENTRANCES
!     I.E. LIFBOL STILL KENT DESPITE ABOVE CHANGE
!
        IF(NPTFR3.GT.0) THEN
!
        DO IP=1,NPTFR3
          IF(NUMLIQ(IP).GE.1) THEN
          IF(DIRFLU(NUMLIQ(IP)).EQ.2.AND.LIFBOL%I(IP).EQ.KENT) THEN
            I=NBOR3%I(IP)
!            LAMBDA=-FLUEXTPAR%R(I)*DT/
!     &      (MAX(VOLUNPAR%R(I),1.D-10)-FLUEXTPAR%R(I)*DT)
!            FN%R(I)=FN%R(I)+LAMBDA*(FBORL%R(IP)-FN%R(I))
!           CORRECTION OF FLUX
!           IN THE PROOF OF MASS-CONSERVATION, FLUEXT IS MULTIPLIED
!           BY FN INSTEAD OF FBOR, TO INTERPRET THE ADDED MASS AS
!           A FLUX THIS CORRECTION IS NECESSARY
!           HERE IT IS THE FN MODIFIED ABOVE
!           EVEN IF NOT CALFLU (CHEAPER)
!            FLUXF=FLUXF+(FBORL%R(IP)-FN%R(I))*FLUEXT%R(I)*DT
!           AVOIDS A DIRICHLET TREATMENT HEREAFTER AND BY DIFF3D -
!           WILL BE RESTORED AFTER DIFF3D
            LIFBOL%I(IP)=KSORT
          ENDIF
          ENDIF
        ENDDO
!
        ENDIF
!
!=======================================================================
!
!     PUTS DIRICHLET VALUES IN FN
!     MAY HAVE NO EFFECT IF TREATMENT OF FLUXES AT THE BOUNDARIES=2
!     BECAUSE LIFBOL CHANGED ABOVE
!
      IF(NPTFR3.GT.0) THEN
        DO IPTFR=1,NPTFR3
          IF(LIFBOL%I(IPTFR).EQ.KENT .OR.
     &       LIFBOL%I(IPTFR).EQ.KENTU.OR.
     &       LIFBOL%I(IPTFR).EQ.KADH) THEN
             FN%R(NBOR3%I(IPTFR)) = FBORL%R(IPTFR)
          ENDIF
        ENDDO
      ENDIF
!
!     HERE BOTTOM AND FREE SURFACE SHOULD BE TREATED AS WELL
!
!=======================================================================
!
!     3D ADVECTION
!
!=======================================================================
!
!     WITH DISTRIBUTIVE SCHEMES, RIGHT-HAND SIDE MUST BE
!     IN INTEGRATED FORM 
!
!       S0F2 WILL BE MASS-MATRIX * S0F ASSEMBLED IN PARALLEL
!
        S0F2=>TRAV3%ADR(10)%P
        S0F2%TYPR=S0F%TYPR
!
        IF(S0F%TYPR.NE.'0') THEN
!
          CALL VECTOR(S0F2,'=','MASVEC          ',IELM3,1.D0,
     &                S0F,S0F,S0F,S0F,S0F,S0F,MESH3D,MSK,MASKEL)
          IF(NCSIZE.GT.1) CALL PARCOM(S0F2,2,MESH3D)
!
        ENDIF        
!
!
!-----------------------------------------------------------------------
!>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
!XXX  You may have to find a way not to re-do the geometrical and
!XXX    hydrodynamic parts for every tracers
!-----------------------------------------------------------------------
!###> SEB @ HRW: BCT's scheme for advection of tracers
!     PERFORM ADVECTION STEP USING CENTRAL-UPWIND SCHEME
!
!=======================================================================
!     Geometric considerations                                  /!\ move
!
!~~~> Representative area around each 2D node
!     - input: MESH2D
!     - output: T2_01 (representative area around a 2D node)
!     - intermediates: none
      CALL VECTOR(T2_01,'=','MASBAS          ',11,1.D0,
     &       SVIDE,SVIDE,SVIDE,SVIDE,SVIDE,SVIDE,MESH2D,MSK,MASKEL)
!
!~~~> Representative area around each 3D node, duplicating the 2D
!     - input: T2_01
!     - output: T3_01 (representative area around a 3D node)
!     - intermediates: none
      DO IPLAN = 1,NPLAN
         DO IPOIN2 = 1,NPOIN2
            IPOIN3 = IPOIN2 + NPOIN2*(IPLAN-1)
            T3_01%R(IPOIN3) = T2_01%R(IPOIN2)
         ENDDO
      ENDDO
!
!~~~> Store former mesh position MESH3D%ZN
!     ! unfortunately, ZPROP already includes modifications from CALCOT)
!      CALL OS( 'X=Y     ', MESH3D%ZN, ZPROP, ZPROP, 1.D0 )
!     ! so you can only work it back from VOLUN
!     - input: VOLUN, T3_01
!     - output: MESH3D%ZN (former mesh elevation)
!     - intermediates: T3_03 and T3_02
      CALL OS( 'X=Y/Z   ' , X=T3_03 , Y=VOLUN , Z=T3_01 , C=1.D0 )
      CALL OS( 'X=C     ' , X=T2_02 , C=0.D0 )
      DO IPOIN2 = 1,NPOIN2                             ! /!\ bed changes
         MESH3D%ZN%R(IPOIN2) = MESH3D%Z%R(IPOIN2)
         T2_02%R(IPOIN2) = T3_03%R(IPOIN2)
         T2_03%R(IPOIN2) = MESH3D%Z%R(IPOIN2) + T3_03%R(IPOIN2)
         DO IPLAN = 2,NPLAN
            IPOIN3 = IPOIN2 + NPOIN2*(IPLAN-1)
            MESH3D%ZN%R(IPOIN3) = T2_03%R(IPOIN2) + T2_02%R(IPOIN2)
            T2_02%R(IPOIN2) = T3_03%R(IPOIN3) - T2_02%R(IPOIN2)
            T2_03%R(IPOIN2) = T3_03%R(IPOIN3) + T2_03%R(IPOIN2)
         ENDDO
      ENDDO
!
!=======================================================================
!     Explicit source terms from a hydro viewpoint only         /!\ move
!
!~~~> Hydrodynamic sources for continuity equation
!     - input: SOURCES
!     - output: S0F (hydro discharge only, converter in W)
!     - intermediates: T3_03 (where SOURCES is positive)
! /!\ IF YAS0F .AND. ... OPTSOU is 2 in TELEMAC-3D ?!
      CALL OS( 'X=C     ' , X=S0F , C=0.D0 )
      DO I = 1,NSCE
         CALL OS( 'X=+(Y,C)' , X=T3_03 , Y=SOURCES%ADR(I)%P , C=0.D0 )
         CALL OS( 'X=X+CY/Z' , X=S0F , Y=T3_03 , Z=T3_01, C=1.D0  )
      ENDDO
! \!/ ENDIF YAS0F .AND. ...
!
!~~~> TODO: Hydrodynamic sinks for continuity equation
!
!=======================================================================
!     Get to W through the local continuity equations
!
!~~~> Sum of hydrodynamics fluxes at n+1 combined with mesh advection
!     - input: S0F, DT, U,V, GRADZF, MESH3D%Z and MESH3D%ZN
!     - output: T3_02 (vertical velocity for tracer and mesh combined)
!       Minus sign is necessary because of XMUL in the call to VECTOR      
!     - intermediates: T2_02
!
      DO IPOIN2 = 1,NPOIN2
         T2_02%R(IPOIN2) = 0.D0
         DO IPLAN = 1,NPLAN-1
            IPOIN3 = IPOIN2 + NPOIN2*(IPLAN-1)
            IPOIN4 = IPOIN3 + NPOIN2
!~~>     div( U?,V?,. ) + sources => set continuity T3_02 = W hydro
            T3_02%R(IPOIN3) = - S0F%R(IPOIN3) - T2_02%R(IPOIN2)
!     &         + U%R(IPOIN3)*GRADZF%ADR(1)%P%R(IPOIN3)
!     &         + V%R(IPOIN3)*GRADZF%ADR(2)%P%R(IPOIN3)
            T2_02%R(IPOIN2) = -T3_02%R(IPOIN3)
!~~>     include mesh advection in T3_02 = W total
            T3_02%R(IPOIN3) = T3_02%R(IPOIN3)
     &         + ( MESH3D%Z%R(IPOIN3)-MESH3D%ZN%R(IPOIN3) )/( 2.D0*DT )
     &         + ( MESH3D%Z%R(IPOIN4)-MESH3D%ZN%R(IPOIN4) )/( 2.D0*DT )
         ENDDO
      ENDDO
!
!=======================================================================
!     Construct advection matrix and forcing/source term
!     /!\ This is a hack -- TRY REMOVING
      IF( MESH3D%M%TYPEXT.NE.'Q' ) THEN
         CALL OM( 'M=X(M)  ' , MESH3D%M,MESH3D%M, SVIDE,0.D0,MESH3D )
      ENDIF
! 1) Terms of the matrix corresponding to implicit part of the
!     H_ij fluxes
         CALL MATRIX(MTRA1,'M=N     ','BCT_TR_MTX_1E   ',41,41,DT*TETAT,
     *               SVIDE,SVIDE,SVIDE,U,V,T3_02,MESH3D,MSK,MASKEL)
! 2) Terms of the matrix corresponding to implicit outflow boundary
         CALL MATRIX(MTRA1,'M=M+N   ','BCT_TR_MTX_1B   ',41,41,DT,
     *               SVIDE,SVIDE,SVIDE,U,V,T3_02,MESH3D,MSK,MASKEL)
! 3) Completing the left-hand-side AM1 := I + DT*MTRA1
         IF (NCSIZE.GT.1) THEN
            CALL OS('X=X+YZ  ',X=MTRA1%D,Y=VOLU,Z=MESH3D%FAC)
         ELSE
            CALL OS('X=X+Y   ',X=MTRA1%D,Y=VOLU)
         END IF
!-----------------------------------------------------------------------
!     Construct the second member righthand side
!
      CALL OS( 'X=C     ' , X=SEM3D , C=0.D0 )
! 1) Part proportional to 1-TETAT for semi-implicit tracer
      CALL VECTOR(SEM3D ,'+','BCT_TR_RHS_1E   ',41,-DT*(1.D0-TETAT),
     &           FN,SVIDE,SVIDE,U,V,T3_02,MESH3D,MSK,MASKEL)
! 2) Part corresponding to the explicit inflow boundary
      CALL VECTOR(SEM3D ,'+','BCT_TR_RHS_1B   ',41,-DT,
     &           FBORL,SVIDE,SVIDE,U,V,T3_02,MESH3D,MSK,MASKEL)
! 3) Add a constant part involving gradients that is always explicit
!>         CALL VECTOR(SM ,'+','BCT_2DTR_RHS2E  ',11,
!>     &              -DT,F,S,T1,
!>     &              UCONV,VCONV,S,MESH,MSK,MASKEL)
! 4) Explicit treatment of gradients at inflow boundaries
!>         CALL VECTOR(SM ,'+','BCT_2DTR_RHS2B  ',11,
!>     &              -DT,FBOR,S,T1,
!>     &              UCONV,VCONV,S,MESH,MSK,MASKEL)
! 5) Explicit treatment of (+) sources, already on more than one node
      CALL OS( 'X=C     ' , X=S0F , C=0.D0 )
      DO I = 1,NSCE
         CALL OS( 'X=+(Y,C)' , X=T3_03 , Y=SOURCES%ADR(I)%P , C=0.D0 )
         CALL OS( 'X=X+CY  ' , X=S0F , Y=T3_03 , C=FSCE(I)*DT )
      ENDDO
      CALL OS( 'X=X+Y   ' , X=SEM3D , Y=S0F )
! 6) Completing the right-hand-side RHS := hFC - DT*SM
      IF( NCSIZE.GT.1 ) THEN
         CALL OS('X=YZ    ',X=T3_03,Y=FN,Z=MESH3D%FAC)
         CALL OS('X=X+YZ  ',X=SEM3D,Y=T3_03,Z=VOLUN)
      ELSE
         CALL OS('X=X+YZ  ',X=SEM3D,Y=FN,Z=VOLUN)
      ENDIF
!
!<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
!
!=======================================================================
!
!     3D DIFFUSION
!
!=======================================================================
!
!
!=======================================================================
!
!     SOLVES THE LINEAR SYSTEM
!
!=======================================================================
!
! /!\ SOLVE WILL CHANGE THE VALUES OF T3_0n
      CALL SOLVE(FD,MTRA1,SEM3D,TRAV3,SLVDIF,INFOR,MESH3D,MTRA2)
!
!-----------------------------------------------------------------------
!
!     ADVECTIVE FLUXES AND SOURCES
!
!-----------------------------------------------------------------------
!
!     RESTORES ORIGINAL LIFBOL FROM SECOND DIMENSION
!
      DO IP=1,NPTFR3
        LIFBOL%I(IP)=LIFBOL%I(IP+NPTFR3)
      ENDDO
!
!     S0F%TYPR RESTORED (S0F MAY BE USED ELSEWHERE, E.G. IN A FURTHER
!                        SUB ITERATION)
!
      S0F%TYPR=S0FTYPR
!
!-----------------------------------------------------------------------
!
      RETURN
      END
!
!                    *****************
                     SUBROUTINE CONDIM
!                    *****************
!
!
!***********************************************************************
! TELEMAC3D   V6P2                                   21/08/2010
!***********************************************************************
!
!brief    INITIALISES VELOCITY, DEPTH AND TRACERS.
!
!history  JACEK A. JANKOWSKI PINXIT
!+        **/03/1999
!+
!+   FORTRAN95 VERSION
!
!history
!+        20/04/2007
!+
!+   ADDED INITIALISATION OF DPWAVE
!
!history
!+        23/01/2009
!+
!+   ADDED CHECK OF ZSTAR
!
!history
!+        16/03/2010
!+
!+   NEW OPTIONS FOR BUILDING THE MESH IN CONDIM, SEE BELOW
!
!history  J-M HERVOUET(LNHE)
!+        05/05/2010
!+        V6P0
!+   SUPPRESSED INITIALISATION OF DPWAVE
!
!history  N.DURAND (HRW), S.E.BOURBAN (HRW)
!+        13/07/2010
!+        V6P0
!+   Translation of French comments within the FORTRAN sources into
!+   English comments
!
!history  N.DURAND (HRW), S.E.BOURBAN (HRW)
!+        21/08/2010
!+        V6P0
!+   Creation of DOXYGEN tags for automated documentation and
!+   cross-referencing of the FORTRAN sources
!
!history  M.S.TURNBULL (HRW), N.DURAND (HRW), S.E.BOURBAN (HRW)
!+        C.-T. PHAM (LNHE)
!+        19/07/2012
!+        V6P2
!+   Addition of the TPXO tidal model by calling CONDI_TPXO
!+   (the TPXO model being coded in module TPXO)
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE INTERFACE_TELEMAC3D, EX_CONDIM => CONDIM
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC3D
      USE TPXO
!
      IMPLICIT NONE
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
!-----------------------------------------------------------------------
!
      INTEGER IPLAN, I,J
!XXX> SEB @ HRW: TRACER ADVECTION FLUME TEST
      INTEGER :: IPOIN
      DOUBLE PRECISION :: xo,lo
!###< SEB @ HRW
!
!***********************************************************************
!
!     ORIGIN OF TIME
!
      IF(.NOT.SUIT2) AT  = 0.D0
!
!     INITIALISES H, THE WATER DEPTH
!
      IF(.NOT.SUIT2) THEN
!
      IF(CDTINI(1:10).EQ.'COTE NULLE'.OR.
     &   CDTINI(1:14).EQ.'ZERO ELEVATION') THEN
        CALL OS( 'X=C     ' ,X=H,C=0.D0)
        CALL OV( 'X=X-Y   ' , H%R , Z , Z , 0.D0 , NPOIN2 )
      ELSEIF(CDTINI(1:14).EQ.'COTE CONSTANTE'.OR.
     &       CDTINI(1:18).EQ.'CONSTANT ELEVATION') THEN
        CALL OS( 'X=C     ' ,X=H,C=COTINI)
        CALL OV( 'X=X-Y   ' , H%R , Z , Z , 0.D0 , NPOIN2 )
      ELSEIF(CDTINI(1:13).EQ.'HAUTEUR NULLE'.OR.
     &       CDTINI(1:10).EQ.'ZERO DEPTH') THEN
        CALL OS( 'X=C     ' ,X=H,C=0.D0)
      ELSEIF(CDTINI(1:17).EQ.'HAUTEUR CONSTANTE'.OR.
     &       CDTINI(1:14).EQ.'CONSTANT DEPTH') THEN
        CALL OS( 'X=C     ' ,X=H,C=HAUTIN)
      ELSEIF(CDTINI(1:25).EQ.'ALTIMETRIE SATELLITE TPXO'.OR.
     &       CDTINI(1:24).EQ.'TPXO SATELLITE ALTIMETRY') THEN
        CALL OS('X=-Y    ',X=H,Y=ZF)
        CALL CONDI_TPXO(NPOIN2,MESH2D%NPTFR,MESH2D%NBOR%I,
     &                  X2%R,Y2%R,H%R,U%R,V%R,
     &                  LIHBOR%I,LIUBOL%I,KENT,KENTU,
     &                  GEOSYST,NUMZONE,LATIT,LONGIT,
     &                  T3D_FILES,T3DBB1,T3DBB2,
     &                  MARDAT,MARTIM,INTMICON)
      ELSEIF(CDTINI(1:13).EQ.'PARTICULIERES'.OR.
     &       CDTINI(1:10).EQ.'PARTICULAR'.OR.
     &       CDTINI(1:07).EQ.'SPECIAL') THEN
!     USER INPUT :
!     PROGRAM HERE SPECIAL INITIAL CONDITIONS ON DEPTH
        IF(LNG.EQ.1) WRITE(LU,10)
        IF(LNG.EQ.2) WRITE(LU,11)
10      FORMAT(1X,'CONDIM : AVEC DES CONDITIONS INITIALES PARTICULIERES'
     &      ,/,1X,'         VOUS DEVEZ MODIFIER CONDIM')
11      FORMAT(1X,'CONDIM : WITH SPECIAL INITIAL CONDITIONS'
     &      ,/,1X,'         YOU HAVE TO MODIFY CONDIM')
        CALL PLANTE(1)
        STOP
!     END OF SPECIAL INITIAL CONDITIONS
!     END OF USER INPUT
      ELSE
        IF(LNG.EQ.1) THEN
        WRITE(LU,*) 'CONDIM : CONDITION INITIALE NON PREVUE : ',CDTINI
        ENDIF
        IF(LNG.EQ.2) THEN
        WRITE(LU,*) 'CONDIM: INITIAL CONDITION UNKNOWN: ',CDTINI
        ENDIF
        STOP
      ENDIF
      ELSE
        IF(LNG.EQ.1) WRITE(LU,*) 'HAUTEUR LUE DANS LE FICHIER BINAIRE 1'
        IF(LNG.EQ.2) WRITE(LU,*) 'DEPTH IS READ IN THE BINARY FILE 1'
      ENDIF
!
!     CLIPS H
!
      DO I=1,NPOIN2
        H%R(I)=MAX(H%R(I),0.D0)
      ENDDO
!
      CALL OS ('X=Y     ',X=HN,Y=H)
!
!-----------------------------------------------------------------------
!
!     DATA TO BUILD VERTICAL COORDINATES IN CALCOT
!
!     TRANSF IS KEYWORD "MESH TRANSFORMATION"
!     IF TRANSF = 0, SUBROUTINE CALCOT MUST BE IMPLEMENTED BY THE USER
!
!     AN EQUIVALENT OF TRANSF MUST BE GIVEN FOR EVERY PLANE:
!
!     POSSIBLE VALUES OF TRANSF_PLANE :
!
!     1 : SIGMA TRANSFORMATION WITH EVENLY SPACED PLANES
!     2 : SIGMA TRANSFORMATION WITH PROPORTIONS GIVEN IN ZSTAR
!     3 : PRESCRIBED ELEVATION GIVEN IN ZPLANE
!
!     STANDARD BELOW IS: EVENLY SPACED PLANES, NO OTHER DATA REQUIRED
!
      DO IPLAN = 1,NPLAN
        TRANSF_PLANE%I(IPLAN)=1
      ENDDO
!
!     OTHER EXAMPLES:
!
!     EXAMPLE 1: ALL PLANES WITH PRESCRIBED ELEVATION
!
!     DO IPLAN = 1,NPLAN
!       TRANSF_PLANE%I(IPLAN)=3
!     ENDDO
!     ZPLANE%R(2)=-7.D0
!     ZPLANE%R(3)=-4.D0
!     ...
!     ZPLANE%R(NPLAN-1)=-0.05D0
!
!
!     EXAMPLE 2: SIGMA TRANSFORMATION WITH GIVEN PROPORTIONS
!
!     DO IPLAN = 1,NPLAN
!       TRANSF_PLANE%I(IPLAN)=2
!     ENDDO
!     ZSTAR%R(1)=0.D0
!     ZSTAR%R(2)=0.02D0
!     ZSTAR%R(3)=0.1D0
!     ...
!     ZSTAR%R(NPLAN-1)=0.95D0
!     ZSTAR%R(NPLAN)=1.D0
!
!
!     EXAMPLE 3: ONE PLANE (NUMBER 4) WITH PRESCRIBED ELEVATION
!                AND SIGMA ELSEWHERE
!
!     DO IPLAN = 1,NPLAN
!       TRANSF_PLANE%I(IPLAN)=1
!     ENDDO
!     TRANSF_PLANE%I(4)=3
!     ZPLANE%R(4)=-3.D0
!
!
!     EXAMPLE 4: ONE PLANE WITH PRESCRIBED ELEVATION
!                AND 2 SIGMA TRANSFORMATIONS, WITH NPLAN=7
!                SIGMA TRANSFORMATIONS ARE MEANT BETWEEN
!                BOTTOM, FIXED ELEVATION PLANES AND FREE SURFACE
!                THE VALUES OF ZSTAR ARE LOCAL FOR EVERY
!                SIGMA TRANSFORMATION: 0. FOR LOWER FIXED PLANE
!                                      1. FOR UPPER FIXED PLANE
!
!     DO IPLAN = 1,7
!       TRANSF_PLANE%I(IPLAN)=2
!     ENDDO
!     TRANSF_PLANE%I(4)=3
!     ZPLANE%R(4)=3.D0
!     ZSTAR%R(2)=0.2D0
!     ZSTAR%R(3)=0.8D0
!     ZSTAR%R(5)=0.1D0
!     ZSTAR%R(6)=0.9D0
!
!
!***********************************************************************
!
!     COMPUTES ELEVATIONS
!     IF IT IS A CONTINUATION, WILL BE DONE AFTER CALLING 'SUITE'
!
      IF(DEBU) CALL CALCOT(Z,H%R)
!
!***********************************************************************
!
!     INITIALISES VELOCITIES
!
      IF(SUIT2) THEN       
        DO I=1,NPLAN
          DO J=1,NPOIN2
           U%R((I-1)*NPOIN2+J)=U2D%R(J)
           V%R((I-1)*NPOIN2+J)=V2D%R(J)
          ENDDO
        ENDDO
      ELSE
!XXX> SEB @ HRW: TRACER ADVECTION FLUME TEST
        CALL OS( 'X=C     ' , X=U, C=1.D0 )
!        CALL OS( 'X=0     ' , X=U )
!###< SEB @ HRW
        CALL OS( 'X=0     ' , X=V )
      ENDIF
!
      CALL OS( 'X=0     ' , X=W )
!
!-----------------------------------------------------------------------
!
!     INITIALISES TRACERS
!
      IF(NTRAC.GT.0) THEN
        DO I=1,NTRAC
          CALL OS( 'X=C     ', X=TA%ADR(I)%P, C=TRAC0(I))
        ENDDO
      ENDIF
!XXX> SEB @ HRW: TRACER ADVECTION FLUME TEST
!~~~> One and Co.
      xo = 0.D0
      IF(NTRAC.GT.3) THEN
         DO IPOIN = 1,NPOIN3
            TA%ADR(4)%P%R(IPOIN) = 0.D0
         ENDDO
      ENDIF
      IF(NTRAC.GT.2) THEN
        DO IPOIN = 1,NPOIN3
          TA%ADR(3)%P%R(IPOIN) = exp(-(X(IPOIN)-30.0)**2/40.0)
        ENDDO
      ENDIF
      IF(NTRAC.GT.1) THEN
        DO IPOIN = 1,NPOIN3
          TA%ADR(2)%P%R(IPOIN) = 0.D0
        ENDDO
      ENDIF
      IF(NTRAC.GT.0) THEN
        xo = xo + 200.D0/20.D0
        DO IPOIN = 1,NPOIN3
!          TA%ADR(1)%P%R(IPOIN) = X(IPOIN)/200.D0
           IF( X(IPOIN).LT.xo .OR. X(IPOIN).GT.(2*xo) ) THEN
             TA%ADR(1)%P%R(IPOIN) = 1.D0
           ELSE
             TA%ADR(1)%P%R(IPOIN) = 0.D0
           ENDIF
        ENDDO
      ENDIF
!###< SEB @ HRW
!
!
!-----------------------------------------------------------------------
!   INITIALISES THE K-EPSILON MODEL (OPTIONAL)
!   WHEN DONE: AKEP = .FALSE.
!
      AKEP=.TRUE.
!
!     IF(ITURBV.EQ.3) THEN
!
!       HERE INITIALISES K AND EPSILON
!
!       AKEP = .FALSE.
!     ENDIF
!
!-----------------------------------------------------------------------
!
! INITIALISES THE PRESSURE FIELDS TO 0.0
! 
      IF(NONHYD) THEN
        CALL OS('X=C     ',X=DP,C=0.D0)
        WRITE (LU,*) 'CONDIM: DYNAMIC PRESSURE INITIALISED TO ZERO'
        CALL OS('X=C     ',X=PH,C=0.D0)
        WRITE (LU,*) '        HYDROSTATIC PRESSURE INITIALISED TO ZERO.'
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
