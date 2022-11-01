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
     & TRAV3,MESH2D,MATR2H,H,OPTBAN,TETAT,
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
      USE DECLARATIONS_TELEMAC3D, ONLY: DM1,GRAZCO,GRADZF,VOLU3D,
     $                                  VOLU2D,FLODEL
!      USE INTERFACE_TELEMAC3D, EX_CVDF3D_BCT => CVDF3D_BCT
      IMPLICIT NONE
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
      INTEGER, INTENT(IN)             :: OPTBAN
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
      TETAT = 0.6D0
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
     &         S0F,S0F,S0F,S0F,S0F,S0F,MESH2D,MESH3D,MSK,MASKEL)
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
     &       SVIDE,SVIDE,SVIDE,SVIDE,SVIDE,SVIDE,
     &       MESH2D,MESH2D,MSK,MASKEL)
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
! Define T3_02 to be downward vertical velocity used for advection
!
      IS = MESH2D%NSEG*NPLAN
      DO IPLAN = 1,NPLAN-1
        DO IPOIN2 = 1,NPOIN2
          IPOIN3=IPOIN2+(IPLAN-1)*NPOIN2
          T3_02%R(IPOIN3) = FLODEL%R(IS+IPOIN3)/VOLU2D%R(IPOIN2)
        END DO
      END DO
!
!=======================================================================
!     Construct advection matrix and forcing/source term
!     /!\ This is a hack -- TRY REMOVING
c      IF( MESH3D%M%TYPEXT.NE.'Q' ) THEN
c         CALL OM( 'M=X(M)  ' , MESH3D%M,MESH3D%M, SVIDE,0.D0,MESH3D )
c      ENDIF
! 1) Terms of the matrix corresponding to implicit part of the
!     H_ij fluxes
      CALL MATRIX(MTRA1,'M=N     ','BCT_TR_MTX_1E   ',41,41,DT*TETAT,
     &        SVIDE,SVIDE,SVIDE,U,V,T3_02,MESH2D,MESH3D,MSK,MASKEL)
! 2) Terms of the matrix corresponding to implicit outflow boundary
      CALL MATRIX(MTRA1,'M=M+N   ','BCT_TR_MTX_1B   ',41,41,DT,
     &        SVIDE,SVIDE,SVIDE,U,V,T3_02,MESH2D,MESH3D,MSK,MASKEL)
! 3) Completing the left-hand-side AM1 := I + DT*MTRA1
      CALL OS('X=X+Y   ',X=MTRA1%D,Y=VOLU)
!-----------------------------------------------------------------------
!     Construct the second member righthand side
!
!     SET HALO
!
      IF (NCSIZE.GT.1) THEN
        CALL SET_HALO(FN%R,MESH2D,NPOIN2,NPOIN3,NPLAN)
      ENDIF
!
      CALL OS( 'X=C     ' , X=SEM3D , C=0.D0 )
! 1) Part proportional to 1-TETAT for semi-implicit tracer
      CALL VECTOR(SEM3D ,'+','BCT_TR_RHS_1E   ',41,-DT*(1.D0-TETAT),
     &           FN,SVIDE,SVIDE,U,V,T3_02,MESH2D,MESH3D,MSK,MASKEL)
! 2) Part corresponding to the explicit inflow boundary
      CALL VECTOR(SEM3D ,'+','BCT_TR_RHS_1B   ',41,-DT,
     &           FBORL,SVIDE,SVIDE,U,V,T3_02,MESH2D,MESH3D,MSK,MASKEL)
! 3) Add a constant part involving gradients that is always explicit
      CALL VECTOR(SEM3D  ,'+','BCT_TR_RHS_2E   ',41,-DT,
     &           FN,SVIDE,SVIDE,U,V,T3_02,MESH2D,MESH3D,MSK,MASKEL)
! 4) Explicit treatment of gradients at inflow boundaries
!>      CALL VECTOR(SEM3D  ,'+','BCT_TR_RHS_2B   ',41,-DT,
!>     &           FBORL,SVIDE,SVIDE,U,V,T3_02,MESH2D,MESH3D,MSK,MASKEL)
! 5) Explicit treatment of (+) sources, already on more than one node
      CALL OS( 'X=C     ' , X=S0F , C=0.D0 )
      DO I = 1,NSCE
         CALL OS( 'X=+(Y,C)' , X=T3_03 , Y=SOURCES%ADR(I)%P , C=0.D0 )
         CALL OS( 'X=X+CY  ' , X=S0F , Y=T3_03 , C=FSCE(I)*DT )
      ENDDO
      CALL OS( 'X=X+Y   ' , X=SEM3D , Y=S0F )
! 6) Completing the right-hand-side RHS := hFC - DT*SM
      CALL OS('X=X+YZ  ',X=SEM3D,Y=FN,Z=VOLUN)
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