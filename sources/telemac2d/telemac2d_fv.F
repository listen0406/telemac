!                   ***********************
                    SUBROUTINE TELEMAC2D_FV
!                   ***********************
!
     &(PASS,ATDEP,NITER,CODE,DTDEP,DOPRINT,NITERORI,
     & CONVERGENCE_LEVEL)
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!>@brief  Solves the Shallow Water Equations system using finite volume
!!        schemes. Initialization step
!
!>@history  N.GOUTAL; INRIA
!!        22/03/1998
!!
!!   ROE SCHEME (NG); KINETIC SCHEMES (INRIA)
!
!>@history  J-M HERVOUET (LNHE)
!!        05/09/2007
!!
!!   MULTIPLE TRACERS
!
!>@history  N.DURAND (HRW), S.E.BOURBAN (HRW)
!!        13/07/2010
!!        V6P0
!!   Translation of French comments within the FORTRAN sources into
!!   English comments
!
!>@history  N.DURAND (HRW), S.E.BOURBAN (HRW)
!!        21/08/2010
!!        V6P0
!!   Creation of DOXYGEN tags for automated documentation and
!!   cross-referencing of the FORTRAN sources
!
!>@history  R. ATA (EDF-LNHE)
!!        03/15/2011
!!        V6P1
!!    CHANGE EXPLICIT EULER BY NEWMARK SCHEME
!!    ADD TCHAMEN AND ZOKAGOA FLUXES
!
!>@history  R. ATA (EDF-LNHE)
!!        07/15/2012
!!        V6P2
!!     ADD HLLC AND WAF FLUXES
!
!>@history  R. ATA (EDF-LNHE)
!!
!!        01/07/2013
!!        V6P3
!!      adaptation with the new data structure (common with FEM)
!!      remove unused variables
!!      parallel version
!
!>@history  R. ATA
!!        28/01/2014
!!        V7P0
!!    change diemensions of CMI
!!    from (2,NSEG) to (NSEG,2)
!
!>@history S.PAVAN
!!        02/05/2014
!!        V7P0
!!    Initialization of flux_old
!!    for kinetic schemes
!
!>@history R. ATA (EDF R&D-LNHE)
!!        20/06/2014
!!        V7P0
!!    change winf values which are directly
!!    obtained by bord
!!    add parcom_bord after cdl routines
!!    change cdl routines to exactly impose boundary conditions
!!    initiliaze QU,QV and Hn
!!
!>@history R. ATA (EDF R&D-LNHE)
!!        20/01/2015
!!        V7P0
!!    correction for parallelization
!!    parcom_bord removed and parcom placed
!!    after cdl of each scheme
!
!>@history  R. ATA
!!        25/12/2016
!!        V7P2
!!    include rain and evaporation
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!param atdep     [in] starting time when called for coupling
!param code      [in] calling program (if coupling)
!param doprint   [in] for overwriting the keyword on listing
!param dtdep     [in] time step to use when coupling with estel-3d
!param niter     [in] number of iterations when called for coupling
!param pass      [in] -1 : all steps
!+                     0 : only initialisation
!+                     1 : only one computation time-step
!+                     2 : only results writing
!+                     3 : only restart writing
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE COUPLE_MOD
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC2D
      USE OUT_HISTORY
      USE DECLARATIONS_GAIA, ONLY:UCONV_GAI,VCONV_GAI,
     &                            SAVE_UCONV,SAVE_VCONV
      USE METEO_TELEMAC !, ONLY: WINDX,WINDY,PATMOS
      USE DECLARATIONS_WAQTEL, ONLY: WAQPROCESS,IND_SF,IND_CSF,IND_CSF2,
     &                               KIN_MICROPOL
      USE INTERFACE_TELEMAC2D, EX_TELEMAC2D_FV => TELEMAC2D_FV
      USE INTERFACE_GAIA,    ONLY: GAIA_STEP
      USE INTERFACE_TOMAWAC, ONLY: WAC
      USE INTERFACE_KHIONE
      USE GRACESTOP
      USE FRICTION_DEF
!     MODULE SPECIFIC TO COUPLING WITH ESTEL-3D
      USE M_COUPLING_ESTEL3D
!     OIL SPILL MODEL
      USE OILSPILL
!     ALGAE MODEL
      USE ALGAE_TRANSP
!     DELWAQ
      USE TEL4DEL, ONLY: TEL4DELWAQ
      USE INTERFACE_PARALLEL, ONLY : P_MAX,P_MIN
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER,          INTENT(IN) :: PASS,NITER
      DOUBLE PRECISION, INTENT(IN) :: ATDEP
      CHARACTER(LEN=*), INTENT(IN) :: CODE
!     TIME STEP TO USE WHEN COUPLING WITH ESTEL-3D
      DOUBLE PRECISION, INTENT(IN), OPTIONAL :: DTDEP
!     ARE WE STARTING A NEW TIME STEP OR JUST ITERATING?
!     DO WE WANT TELEMAC2D TO OUTPUT IN THE LISTING OR NOT?
      LOGICAL,          INTENT(IN), OPTIONAL :: DOPRINT
      INTEGER,          INTENT(IN), OPTIONAL :: NITERORI
      INTEGER,          INTENT(IN), OPTIONAL :: CONVERGENCE_LEVEL
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
! Both init and time loop
!
! INTEGERS
!
      INTEGER I,STOP2,DISCLIN
      INTEGER IELMX, IERR
!
! REAL SCALARS
!
      DOUBLE PRECISION MODVIT
      DOUBLE PRECISION, PARAMETER :: RAD2DEG = 90.0D0/ACOS(0.0D0)
!
! LOGICALS
!
      LOGICAL INFOGS,YASMH
      LOGICAL CHARR_TEL,SUSP1
      LOGICAL YASMO,YASIS,YAGAI
!
!
!-----------------------------------------------------------------------
!
      INTEGER ITRAC,IVAR
!
!-----------------------------------------------------------------------
!
! ADDED FOR KINETIC SCHEMES
!
      DOUBLE PRECISION SVOID(1)
!
!-----------------------------------------------------------------------
!
!
      INTEGER :: OLD_LEOPRD
!
!-----------------------------------------------------------------------
!
      INTRINSIC MAX

      IELMX = MAX(IELMH,IELMU,IELMT,IELMK,IELME)
!
!-----------------------------------------------------------------------
!
!  VARIABLES TO READ IN THE EVENT OF A CONTINUATION:
!  0 : DISCARD    1 : READ  (SEE SS-PG NOMVAR)
!
!                                 0: OLD PLACE FOR THE TRACER
!
!-----------------------------------------------------------------------
!
!
!=======================================================================
!
! : 1                     INITIALIZATION
!
!=======================================================================
!
#if defined(COMPAD)
      CALL AD_TELEMAC2D_BEGIN
#endif
!
!-----------------------------------------------------------------------
!
      IF(PRESENT(NITERORI)) THEN
        TOTAL_ITER = NITERORI
      ELSE
        TOTAL_ITER = NIT
      ENDIF
      CHARR_TEL=.FALSE.
      DISCLIN=11
!!      NFLOT=0
!
!-----------------------------------------------------------------------
!
!     SET REF_T2D VALUE FOR CONVERGENCE STUDIES
      REF_T2D = 0
      IF (PRESENT(CONVERGENCE_LEVEL)) THEN
        REF_T2D = CONVERGENCE_LEVEL
      ENDIF
!
!-----------------------------------------------------------------------
!     LOGICAL FOR LISTING AND GRAPHICAL OUTPUT
      IMP=.FALSE.
      LEO=.FALSE.
      YAGAI=.FALSE.
      YASIS=.FALSE.
      YASMH=.FALSE.
      IF(PASS.LE.0) COMPLEO=0
!
!-----------------------------------------------------------------------
!
!     INITIALISATION OF CONSTANTS FOR K-EPSILON, + KARMAN+ SA
!
      CALL COSAKE(KARMAN,CMU,C1,C2,SIGMAK,SIGMAE,
     &            ESTAR,SCHMIT,KMIN,KMAX,EMIN,EMAX)
!
      IF(ITURB.EQ.3) THEN
!       WILL HAVE TO INITIALISE K AND EPSILON
        AKEP = .TRUE.
      ELSEIF(ITURB.EQ.6) THEN
!       WILL HAVE TO INTIALISE SPALART-ALLMARAS
        SA=.TRUE.
        CALL COSASA(SIGMANU,NUMIN,NUMAX)
      ELSE
!       SHOULD NOT INITIALISE K NOR EPSILON NEITHER SA
        AKEP = .FALSE.
        SA   = .FALSE.
      ENDIF
!
!-----------------------------------------------------------------------
!
!     FOR TAKING INTO ACCOUNT FLUX LIMITATION OF ARRAY FLULIM IN ADVECTION
!     SCHEMES (SO FAR ONLY FOR TRACERS IN CASE SOLSYS=2 AND OPT_HNEG=2).
!
      IF(LT.EQ.0) THEN
        YAFLULIM=.FALSE.
        YAFLULIMEBE=.FALSE.
        YAFLODEL=.FALSE.
      ENDIF
!
!     FOR READING GRADIENTS IN SELAFIN FILES
!
      IF(NADVAR.GT.0) THEN
        DO IVAR=1,NADVAR
!         SEE NOMVAR_TELEMAC2D
          ALIRE(ADR_TRAC+NTRAC+2*NPERIAF+IVAR) = 1
        ENDDO
      ENDIF
!
!-----------------------------------------------------------------------
!
!     USE DOPRINT TO LIMIT TELEMAC-2D OUTPUTS IN THE LISTING
!
      IF(PRESENT(DOPRINT)) THEN
        LISTIN =  DOPRINT
        ENTET  =  DOPRINT
      ENDIF
!
!-----------------------------------------------------------------------
!
      IF(PASS.LE.0) THEN
        WRITE(LU,*) 'INITIALIZING TELEMAC2D FOR ',CODE
        CALL TELEMAC2D_INIT(CODE)
        WRITE(LU,*) 'TELEMAC2D INITIALIZED'
        IF(PASS.EQ.0) THEN
          RETURN
        ENDIF
      ENDIF
!
!-----------------------------------------------------------------------
!
#if defined COMPAD
      CALL AD_TELEMAC2D_TIMESTEP_BEGIN
#endif
!
!=======================================================================
!
! : 2                     BEGINNING OF TIME LOOP
!
!=======================================================================
!
700   CONTINUE
!
!-----------------------------------------------------------------------
!
!     INITIALIZATION OF LEO
      LEO=.FALSE.
      IMP=.FALSE.
!
!-----------------------------------------------------------------------
!
      IF(PASS.EQ.1) THEN
        IF(CODE(1:7).EQ.'ESTEL3D') THEN
          AT=ATDEP
          NIT=NITER
!         USE THE TIME STEP SPECIFIED BY ESTEL-3D
          IF(PRESENT(DTDEP)) THEN
            DT = DTDEP
            DTCAS = DTDEP
          ENDIF
        ENDIF
      ENDIF
      ! If pass == 2 (writing results only) or pass == 3 (writing restart only)
      IF(PASS.GE.2) GOTO 800
!
666   LT = LT + 1
!
      IF(BRECHE) THEN
        IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING BREACH'
        CALL BREACH
        IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM BREACH'
      ENDIF
!
!
!=======================================================================
!
      IF(DTVARI) THEN
        IF(ABS(AT-(DUREE+AT0)).LT.1.E-14) THEN
!         LAST TIME STEP
          NIT   = LT
          ENTET = LISTIN
          TOTAL_ITER= NIT
        ELSE
!         DUMMY VALUE GREATER THAN LT
          NIT = LT + 10
          TOTAL_ITER = NIT
        ENDIF
      ENDIF
!
      IF((LISPRD*(LT/LISPRD).EQ.LT.AND.LT.GE.PTINIL).OR.
     &   LT.EQ.TOTAL_ITER) THEN
        ENTET=LISTIN
      ELSE
        ENTET=.FALSE.
      ENDIF
!
!     CONSTRAINS TELEMAC-2D OUTPUT IN THE LISTING
!
      IF (PRESENT(DOPRINT)) ENTET = ENTET .AND. DOPRINT
!
      IF(ENTET) CALL ENTETE(2,AT,LT)
!
!  WEATHER CONDITIONS.
!
      IF(VENT.OR.ATMOS.OR.INCLUS(COUPLING,'WAQTEL')) THEN
        CALL METEO(PATMOS%R,WINDX%R,WINDY%R,
     &             CST_WINDX,CST_WINDY,AT,LT,NPOIN,VENT,ATMOS,
     &             T2ATMA,T2ATMB,T2D_FILES,LISTIN,CST_PATMOS,
     &             INCLUS(COUPLING,'WAQTEL'),PLUIE,OPTWIND,WIND_SPD)
        IF(PRESSURE_UNIT.EQ.2) THEN
          CALL OS('X=CX    ', X=PATMOS, C=100.D0)
          CALL OS('X=CX    ', X=PVAP, C=100.D0)
        ENDIF
      ENDIF
!!
!=======================================================================
!
!     COUPLING WITH TOMAWAC
!
      IF(INCLUS(COUPLING,'TOMAWAC').AND.
     &   PERCOU_WAC*((LT-1)/PERCOU_WAC).EQ.LT-1) THEN
!
        CALL CONFIG_CODE(3)
!                                                       WAC2
        IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING TOMAWAC'

        IF(INCLUS(COUPLING,'TOMAWAC2')) THEN
          CALL SEND_COUPLE(1,NPOIN,NVARTEL2TOM,TEL2TOM)
        ENDIF
        CALL T2D_WAC_CPL_UPDATE(PART=1)
        CALL WAC(PART=1)
        IF(INCLUS(COUPLING,'TOMAWAC2')) THEN
          CALL GET_MESH_NPTIR(T2D_FILES(T2DGEO)%FMT,
     &       T2D_FILES(T2DGEO)%LU,NPTIR,IERR)
          CALL RECEIVE_COUPLE(2,NPOIN,NVARTOM2TEL,TOM2TEL)
          ! CONVERT DIRECTIONS BACK
          DO I=1,NPOIN
            IF((ABS(SINDIR%R(I)).GE.1.D-14).OR.
     &          (ABS(COSDIR%R(I)).GE.1.D-14)) THEN
              DIRMOY%R(I) = RAD2DEG * ATAN2(SINDIR%R(I),COSDIR%R(I))
            ELSE
!     POINT HAS NO INFORMATION
              DIRMOY%R(I) = 0.D0
            ENDIF
          ENDDO
        ENDIF
        IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM TOMAWAC'
        CALL CONFIG_CODE(1)
!
      ENDIF
!=======================================================================
!
! BACKUP OF UN, VN, HN, TN, AKN AND EPN (THEY ARE IN FN)
!
      CALL OS('X=Y     ',X=FN,Y=F)
!
!=======================================================================
!
! PREPARES BOUNDARY CONDITIONS FOR WEIRS.
!
      IF(NWEIRS.GT.0) THEN
!
        IF(TYPSEUIL.EQ.1) THEN
          IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING CLSING'
          CALL CLSING(NWEIRS,NPSING,NDGA1,NDGB1,
     &                MESH%X%R,MESH%Y%R,ZF%R,CHESTR%R,NKFROT%I,
     &                KARMAN,ZDIG,PHIDIG,MESH%NBOR%I,
     &                H%R,T,NTRAC,IOPTAN_T2D,T1%R,UBOR%R,VBOR%R,TBOR,
     &                LIHBOR%I,LIUBOR%I,LIVBOR%I,LITBOR,GRAV)
          IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM CLSING'
        ELSEIF(TYPSEUIL.EQ.2) THEN
          IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING CALCUL_Q_WEIR'
          CALL CALCUL_Q_WEIR
          IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM CALCUL_Q_WEIR'
        ELSE
          WRITE(LU,*)'TELEMAC-2D : TYPE OF WEIRS NOT IMPLEMENTED'
        ENDIF
!
      ENDIF
!
! IT IS ASSUMED THAT THE TYPES OF BOUNDARY CONDITIONS DO NOT CHANGE
! DURING THE SUB-ITERATIONS. IF NOT IT IS NECESSARY TO MOVE THE CALLS
! TO KEPSIN, DIFFIN, PROPIN
!
! TYPES OF CONDITIONS FOR THE K-EPSILON MODEL
!
      IF(ITURB.EQ.3) CALL KEPSIN(LIMKEP%I,LIUBOR%I,NPTFR,
     &                           KENT,KENTU,KSORT,KADH,KLOG,
     &                           KINC,KNEU,KDIR)
!
! TYPES OF CONDITIONS FOR THE SPALART-ALLMARAS MODEL
!
      IF(ITURB.EQ.6) CALL SPALALLIN(LIMSA%I, LIUBOR%I, NPTFR,
     &                              KENT, KENTU, KSORT, KADH, KLOG,
     &                              KINC, KNEU, KDIR)
!
! TYPES OF CONDITIONS FOR THE DIFFUSION OF THE TRACER:
!
      IF(NTRAC.GT.0) THEN
        IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING DIFFIN'
        DO ITRAC=1,NTRAC
        CALL DIFFIN(MASKTR,LIMTRA%I,LITBOR%ADR(ITRAC)%P%I,
     &              IT1%I,UCONV%R,VCONV%R,
     &              MESH%XNEBOR%R,MESH%YNEBOR%R,
     &              MESH%NBOR%I,NPTFR,
     &              KENT,KSORT,KLOG,KNEU,KDIR,KDDL,
     &              ICONVFT(ITRAC),
     &              MESH%NELBOR%I,NPOIN,MSK,MASKEL%R,
     &              NFRLIQ,THOMFR,FRTYPE,
     &              TN%ADR(ITRAC)%P,TBOR%ADR(ITRAC)%P,NUMLIQ%I,
     &              MESH%IKLBOR%I,MESH%NELEB,MESH%NELEBX)
        ENDDO
        IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM DIFFIN'
      ENDIF
!
! TYPES OF CONDITIONS FOR THE PROPAGATION:
! REQUIRED FOR THOMFR ?? (OTHERWISE DONE AFTER BORD !)
!
!
      IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING PROPIN'
      CALL PROPIN_TELEMAC2D
     &            (LIMPRO%I,LIMPRO%DIM1,MASK,LIUBOR%I,LIVBOR%I,
     &             LIHBOR%I,MESH%NBOR%I,NPTFR,
     &             KENT,KENTU,KSORT,KADH,KLOG,
     &             KNEU,KDIR,KDDL,CLH%I,CLU%I,CLV%I,
     &             U%ELM,U%R,V%R,GRAV,H%R,NPOIN,
     &             MESH%NELBOR%I,MSK,MASKEL%R,
     &             NFRLIQ,THOMFR,NUMLIQ%I,FRTYPE,
     &             MESH%XNEBOR%R,MESH%YNEBOR%R,MESH%IKLBOR%I,.FALSE.,
     &             MESH%NELEBX,MESH%NELEB)
!    *             MESH%XNEBOR%R,MESH%YNEBOR%R,MESH%IKLBOR%I,ENTET )
!       WARNINGS WILL BE GIVEN AT THE SECOND CALL AFTER BORD
      IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM PROPIN'
!
!=======================================================================
!                 COMPUTES THE FRICTION COEFFICIENTS
!                         VARIABLE IN TIME
!=======================================================================
! CORSTR DOES NOT DO ANYTHING UNLESS MODIFIED BY THE USER.
!
      IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING CORSTR'
      CALL CORSTR
      IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM CORSTR'
!
      CALL FRICTION_CHOICE(1)
!
!=======================================================================
!                 COMPUTES VISCOSITY COEFFICIENTS
!=======================================================================
!
!  COMPUTES DYNAMIC VISCOSITY VISC
!
      IF(ITURB.EQ.1) THEN
!
        CALL OS('X=C     ', X=VISC, C=PROPNU)
!
      ELSEIF(ITURB.EQ.2) THEN
!
        CALL DISPER( VISC , U%R , V%R , H%R , CF%R , ELDER , PROPNU )
!
      ELSEIF(ITURB.EQ.3) THEN
!
        CALL VISTUR(VISC,AK,EP,NPOIN,CMU,PROPNU)
!
      ELSEIF(ITURB.EQ.4) THEN
!
        CALL SMAGOR(VISC,U,V,MESH,T1,T2,T3,T4,MSK,MASKEL,PROPNU)
!
      ELSEIF(ITURB.EQ.5) THEN
!
        CALL MIXLENGTH(VISC,MESH,T1,T2,T3,T4)
!
      ELSEIF(ITURB.EQ.6) THEN
!
        CALL VISTURSA(VISC,VISCSA,NPOIN,PROPNU)
!
      ELSE
!
        IF(LISTIN) THEN
          WRITE(LU,16) ITURB
16        FORMAT(1X,'ITURB=',1I6,'UNKNOWN TURBULENCE MODEL')
        ENDIF
        CALL PLANTE(1)
        STOP
!
      ENDIF
!
!  COEFFICIENT FOR THERMAL DIFFUSION (PRANDTL = 1 FOR NOW)
!  AND THE SAME FOR ALL THE TRACERS
!
      IF(NTRAC.GT.0.AND.DIFT) THEN
        DO ITRAC=1,NTRAC
          CALL OS('X=Y+C   ',X=VISCT%ADR(ITRAC)%P,Y=VISC,
     &                       C=DIFNU(ITRAC)-PROPNU)
        ENDDO
!     IF MICROPOL MODULE IS ACTIVATED, TRACERS BOTTOM SEDIMENT (IND_SF)
!     AND MICROPOLLUTANT ADSORBED BY BOTTOM SEDIMENT (IND_CSF)
!     ARE NEITHER ADVECTED NOR DIFFUSED (NO ADVECTION DONE IN LECDON)
        IF(INCLUS(COUPLING,'WAQTEL').AND.
     &     7*INT(WAQPROCESS/7).EQ.WAQPROCESS) THEN
          CALL OS('X=0     ', X=VISCT%ADR(IND_SF)%P)
          CALL OS('X=0     ', X=VISCT%ADR(IND_CSF)%P)
          IF(KIN_MICROPOL.EQ.2) THEN
            CALL OS('X=0     ', X=VISCT%ADR(IND_CSF2)%P)
          ENDIF
        ENDIF
      ENDIF
!
!  IT IS POSSIBLE TO CORRECT THE VISCOSITY COEFFICIENTS.
!
      CALL CORVIS
!
!=======================================================================
!
! : 3                     INITIALIZATION FOR FV VARIABLES
!
!=======================================================================
!
      CALL INIT_FV(GPRDTIME,ICIN,QU%R,QV%R,FLUX%R,FLUX_OLD%R,W2%R,IVIS,
     &             NEISEG%I,CORR_I,CORR_J,CORR_HL,CORR_HR,CORR_UL,
     &             CORR_UR,CORR_VL,CORR_VR,CORR_ZL,CORR_ZR)
!
      CALL CALDT(DT,DTN,LEO)
!
      IF(SORDER.EQ.2) THEN
        CALL SECOND_ORDER(DSZ%R,BETA,TB%ADR(6)%P%R,TB%ADR(7)%P%R,
     &                    TB%ADR(8)%P%R,TB%ADR(9)%P%R,TB%ADR(10)%P%R,
     &                    LOGFR%I,W2%R,CM1%X%R,CM2%X%R,BM1%X%R,
     &                    BM2%X%R,DT,CORR_I,CORR_J,CORR_HL,CORR_HR,
     &                    CORR_UL,CORR_UR,CORR_VL,CORR_VR,CORR_ZL,
     &                    CORR_ZR,MESH%AIRST%R,MESH%VNOIN%R,
     &                    MESH%ELTSEG%I,MESH%IFABOR%I,MESH%NUBO%I,
     &                    MESH%CMI%R,LIMPRO%I,HC%R,GPRDTIME,LEO)
      ENDIF
!
!=======================================================================
!  SOURCES : COMPUTATION OF INPUTS WHEN VARYING IN TIME
!            IF NO VARIATION IN TIME DSCE2=DSCE AND TSCE2=TSCE
!=======================================================================
!
      IF(NREJET.GT.0.AND.OKREJET) THEN
        DO I=1,NREJET
          DSCE2(I)=DEBSCE(AT,I,DSCE)
        ENDDO
        IF(NTRAC.GT.0) THEN
          DO I=1,NREJET
            DO ITRAC=1,NTRAC
              TSCE2(I,ITRAC)=TRSCE(AT,I,ITRAC)
            ENDDO
          ENDDO
        ENDIF
      ELSEIF(.NOT.OKREJET) THEN
!     WHEN USER GIVE SOURCE REGIONS AND VELOCITIES (BUT NOT FLOWRATES)
        DO I=1, NREG
          MODVIT=SQRT(VUSCE(AT,I)**2+VVSCE(AT,I)**2)
          DSCE2(I)=MODVIT*AREA_P(I)
        ENDDO
!       TO NOT BREAK ALL THE CYCLES WHICH ARE BUILT ON NREJET
        NREJET=NREJEU
        IF(NTRAC.GT.0) THEN
          DO I=1,NREG
            DO ITRAC=1,NTRAC
              TSCE2(I,ITRAC)=TRSCE(AT,I,ITRAC)
            ENDDO
          ENDDO
        ENDIF
      ENDIF
!
!=======================================================================
! BOUNDARY CONDITIONS
!=======================================================================
!
      IF(THOMFR) THEN
!
      CALL CPSTVC(H,T9)
      CALL PREBOR(HBOR%R,UBOR%R,VBOR%R,TBOR,U%R,V%R,H%R,
     &            T9%R,T,MESH%NBOR%I,
     &            NPOIN,NPTFR,NTRAC,NFRLIQ,FRTYPE,NUMLIQ%I)
!
      ENDIF
!
! CALLS THE USER-SUBROUTINE DETERMINING THE BOUNDARY CONDITIONS.
!
      IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING BORD'
      CALL BORD(HBOR%R,UBOR%R,VBOR%R,TBOR,
     &          U,V,H,ZF%R,MESH%NBOR%I,W1DEB,T8,
     &          LIHBOR%I,LIUBOR%I,LITBOR,
     &          MESH%XNEBOR%R,MESH%YNEBOR%R,NPOIN,NPTFR,
     &          NPTFR2,AT,
     &          NDEBIT,NCOTE,NVITES,NTRAC,NTRACE,NFRLIQ,NUMLIQ%I,
     &          KENT,KENTU,PROVEL,MASK,MESH,EQUA,T2D_FILES(T2DIMP)%NAME)
      IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM BORD'
!
! COMPUTES ICE RELATED PROCESSES THROUGH BOUNDARIES (CLOGGING, ETC.)
!
      IF(INCLUS(COUPLING,'KHIONE')) THEN
        IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING BORICE'
        CALL BORICE( H,U,V,TN,AT,LT,DT, W1DEB,T8,
     &    LIUBOR%I,NPTFR,NUMLIQ%I,KLOG,
     &    MASK,MESH,S )
        IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM BORICE'
      ENDIF
!
! COMPUTES LIMPRO, CLU,CLV, CLH AND MASK
!
      IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING PROPIN'
      CALL PROPIN_TELEMAC2D
     &            (LIMPRO%I,LIMPRO%DIM1,MASK,LIUBOR%I,LIVBOR%I,
     &             LIHBOR%I,MESH%NBOR%I,NPTFR,
     &             KENT,KENTU,KSORT,KADH,KLOG,
     &             KNEU,KDIR,KDDL,CLH%I,CLU%I,CLV%I,
     &             U%ELM,U%R,V%R,GRAV,H%R,NPOIN,
     &             MESH%NELBOR%I,MSK,MASKEL%R,
     &             NFRLIQ,THOMFR,NUMLIQ%I,FRTYPE,
     &             MESH%XNEBOR%R,MESH%YNEBOR%R,MESH%IKLBOR%I,ENTET,
     &             MESH%NELEBX,MESH%NELEB)
      IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM PROPIN'
!
! PREPARING THE FRICTION ON THE LATERAL BOUNDARIES
!
      IF(KFROTL.GT.0) THEN
        WRITE(LU,*) 'WITH FINITE VOLUME'
        WRITE(LU,*) 'WALL FRICTION NOT TAKEN INTO ACCOUNT'
        CALL PLANTE(1)
        STOP
      ENDIF

!TODO
!      IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING WALL_FRICTION'
!      CALL WALL_FRICTION(UETUTA%R,AUBOR%R,CFBOR%R,
!     &                   MESH%DISBOR%R,UN%R,VN%R,LIMPRO%I,
!     &                   MESH%NBOR%I,NPTFR,KARMAN,PROPNU,
!     &                   LISRUG,KNEU,
!     &                   IELMU,MESH%IKLBOR%I,MESH%NELEB,MESH%NELEBX)
!      IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM WALL_FRICTION'
!
! K-EPSILON BOUNDARY CONDITIONS: KBOR,EBOR AND AUBOR
!
      IF(ITURB.EQ.3) THEN
        CALL KEPSCL(KBOR%R,EBOR%R,CF%R,
     &              MESH%DISBOR%R,
     &              UN%R,VN%R,HN%R,LIMKEP%I,LIUBOR%I,
     &              MESH%NBOR%I,NPTFR,KARMAN,CMU,C2,ESTAR,
     &              SCHMIT,EMIN,KDIR,
     &              KENT,KENTU,KADH,KLOG,UETUTA%R)
      ENDIF
!
! SA BOUNDARY CONDITIONS : NUBOR
!
      IF(ITURB.EQ.6) THEN
        CALL SPALALLCL(NUBOR%R, LIMSA%I, LIUBOR%I,NPTFR,NUMIN,
     &                 KDIR, KENT, KENTU, KADH, KLOG)
      ENDIF
!
! CALLS THE SYSTEM OF RESOLUTION FOR BOUNDARIES BY THE CHARACTERISTICS
! METHOD (THOMPSON)
!
      IF(THOMFR) THEN
!
      IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING THOMPS'
      CALL THOMPS(HBOR%R,UBOR%R,VBOR%R,TBOR,U,V,T9,
     &            T,ZF,MESH%X%R,MESH%Y%R,MESH%NBOR%I,
     &            FRTYPE,T2,T3,T4,T10,T11,
     &            LIHBOR%I,LIUBOR%I,LIVBOR%I,IT1%I,
     &            CV2%R,CV3%R,TE1%R,HTILD,UTILD,VTILD,
     &            TTILD,T15,MESH%SURDET%R,MESH%IKLE%I,
     &            MESH%IFABOR%I,NELEM,MESH,
     &            MESH%XNEBOR%R,MESH%YNEBOR%R,
     &            NPOIN,NPTFR,DT,GRAV,NTRAC,
     &            NFRLIQ,KENT,KENTU,MSK,MASKEL,
     &            NELMAX,IELM,T5%R,NUMLIQ%I,BM1%X%R,
     &            T12%R,T13%R,T14%R,IT3,IT4,
     &            T17,T18,T19,T20,T21,T22,W1)
      IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM THOMPS'
!
      ENDIF
!
!     CHECKS HBOR BECAUSE THE USER CAN MODIFY BORD AND MAKE A MISTAKE
      CALL CLIP(HBOR,0.D0,.TRUE.,1.D6,.FALSE.,0)
!
!-----------------------------------------------------------------------
!
#if defined COMPAD
      CALL AD_TELEMAC2D_SUBITERATION_BEGIN
#endif
!
      IF(ENTET) CALL ENTETE(6,AT,LT)
!     INFORMATION ON THE METHOD OF RESOLUTION IS GIVEN ONLY
!     IF LISTING IS REQUESTED
      INFOGS=.FALSE.
      IF(INFOGR.AND.ENTET) INFOGS=.TRUE.
!
!  COMPUTES THE DENSITY WHEN IT IS VARIABLE
!
      IF(ROVAR) THEN
!       BEWARE, SALINITY MUST BE HERE THE FIRST TRACER
        CALL VALRO(RO,T,ROEAU)
      ENDIF
!
!  SOURCE TERMS DUE TO TUBES, BRIDGES OR SIPHONS.
!
      IF(NBUSE.GT.0) THEN
        IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING BUSE'
        CALL BUSE(RELAXB,NBUSE,ENTBUS%I,SORBUS%I,GRAV,
     &            H%R,ZF%R,DBUS%R,LRGBUS%R,HAUBUS%R,CLPBUS%I,
     &            ALTBUS%R,CSBUS%R,CEBUS%R,ANGBUS%R,LBUS%R,
     &            NTRAC,T,TBUS,UBUS%R,VBUS%R,U%R,V%R,ENTET,
     &            CV%R,C56%R,CV5%R,C5%R,CTRASH%R,FRICBUS%R,
     &            LONGBUS%R,CIRC%I,DELBUS%R,OPTBUSE,
     &            V2DPAR,DT,SECBUS%R,MAXSCE)
        IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM BUSE'
      ENDIF
!
!  SOURCE TERMS FOR PROPAGATION.
!
      IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING PROSOU'
      CALL PROSOU(FU,FV,SMH,UN,VN,HN,GRAV,
     &            FAIR,WINDX,WINDY,VENT,HWIND,
     &            CORIOL,FCOR,SPHERI,YASMH,YASMO,
     &            MESH%COSLAT,MESH%SINLAT,AT,LT,DT,
     &            NREJET,NREJEU,DSCE2,ISCE,T1,MESH,MSK,MASKEL,
     &            MAREE,MARDAT,MARTIM,PHI0,OPTSOU,COUROU,NPTH,
     &            VARCL,NVARCL,VARCLA,UNSV2D,FXWAVE,FYWAVE,
     &            RAIN,CST_RAINFALL,PLUIE,T2D_FILES,T2DBI1,
     &            BANDEC,
     &            NBUSE,ENTBUS%I,SORBUS%I,DBUS%R,UBUS%R,VBUS%R,
     &            TYPSEUIL,NWEIRS,N_NGHB_W_NODES,
     &            MAXSCE,NREG,PT_IN_POLY,
     &            TNP,AREA_P,EQUA,CF)
      IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM PROSOU'
!
!  PROPAGATION.
!
      HN%DIM1=NPOIN
      ZF%DIM1=NPOIN
!
      IF(INCLUS(COUPLING,'GAIA')) THEN
!
        CALL CONFIG_CODE(6)
!
        SUSP1=GAIA_SUSP
!
!=======================================================================
!       LEO IS COMMON FOR THE OUTPUT OF GAIA AND T2D
        CALL PRERES_TELEMAC2D()
!       COMPUTATION OF COMPLEO OUTSIDE PRERES_TELEMAC2D
        CALL CALC_COMPLEO()
!       KEEP THE SAME GRAPHIC COUNTER FOR T2D AND GAIA
        IF(LEO) COMPLEO=COMPLEO-1
!
!       MANAGE COUPLING PERIOD CALLS
!
        YAGAI = .TRUE.
!
        IF(SUSP1) THEN
!
          IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING GAIA, SUSPENSION'
!
          CALL GAIA_STEP(
     &         LT,LEOPRD_CHARR,LISPRD,TOTAL_ITER,U,V,H,ZF,
     &         CF,CF,CF,CHESTR,CODE1,
     &         U,V,AT,VISC,DT,GAIA_CHARR,SUSP1,
     &         ROEAU,GRAV,
     &         DIRMOY,HM0,TPR5,ORBVEL,LEO,
     &         SURFROL,SURFDIS,GRCOMP=COMPLEO)
          IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM GAIA, SUSPENSION'
!
        ELSEIF(GAIA_CHARR.AND.YAGAI) THEN
!
          IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING GAIA, BEDLOAD'
          CALL GAIA_STEP(
     &         LT,LEOPRD_CHARR,LISPRD,TOTAL_ITER,U,V,H,ZF,
     &         CF,CF,CF,CHESTR,CODE1,
     &         U,V,AT+DT,VISC,DT,GAIA_CHARR,SUSP1,
     &         ROEAU,GRAV,
     &         DIRMOY,HM0,TPR5,ORBVEL,LEO,
     &         SURFROL,SURFDIS,GRCOMP=COMPLEO)
!
          IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM GAIA, BEDLOAD'
        ENDIF
!
!
        CALL CONFIG_CODE(1)

      ENDIF
!
!       CM1%D%R : HT
!
!=======================================================================
!
! 4                FLUXES COMPUTATION
!
!=======================================================================
!
      IF(NTRAC.GT.0) THEN
        CALL INIT_TRAC(HT,SMTR,FLUXT,FLUHTEMP,MASSOU,FLUTENT,
     &                 FLUTSOR,FLBOR,MESH)
      ENDIF
!
      CALL FLUX_FV(W2%R,LIMPRO%I,MESH%NUBO%I,MESH%VNOIN%R,FLUX%R,
     &             FLUSOR,FLUENT,FLBOR,MESH%ELTSEG%I,MESH%IFABOR%I,
     &             FLUHTEMP,NEISEG%I,UBOR,VBOR)
!
      IF(NTRAC.GT.0) THEN
        CALL FLUX_TRAC(MESH%NUBO%I,IKLE%I,FLUTENT,FLUTSOR,
     &                 MESH%CMI%R,TE1%R,TE2%R,TB%ADR(3)%P%R,
     &                 TB%ADR(4)%P%R,MESH%DPX%R,MESH%DPY%R,BETA,DSZ%R,
     &                 MESH%AIRST%R,HC%R,FLUXT,MESH%ELTSEG%I,
     &                 MESH%IFABOR%I,MESH%VNOIN%R,FLBOR)
      ENDIF
!
      CALL DIFFUSION_FV(FLUX%R,FLUXT,IVIS,FLBOR,W2%R,CM1%X%R,CM2%X%R,
     &                  BM1%X%R,BM2%X%R,TE1%R,TE2%R,TB%ADR(3)%P%R,
     &                  TB%ADR(4)%P%R)
!
      IF(ENTET) WRITE(LU,*) 'TIME-STEP: ',DT
!
!
!=======================================================================
!
! 5                TIME UPDATE
!
!=======================================================================
!
      CALL MAJZZ(W2%R,HT,FLUX%R,FLUX_OLD%R,QU%R,QV%R,LIMPRO%I)
!
      CALL SOURCE_MOMENT(W2%R,YASMO)
!
      CALL FV_BALANCE(MASSES,MASS_RAIN,YASMH,SMH%R,H%R,QU%R,QV%R,FLUX%R,
     &                FLUX_OLD%R,W2%R,HT,U%R,V%R,T,FLUXT_OLD,MASSOU)
!
!     END OF SPECIFIC PART 2 FROM VOLFIN
!
!
!     COMPATIBLE VELOCITY FIELD IN CONTINUITY EQUATION
!     USED BY GAIA AND DELWAQ
      CALL OV ('X=Y     ', X=UDEL%R, Y=U%R, DIM1=NPOIN)
      CALL OV ('X=Y     ', X=VDEL%R, Y=V%R, DIM1=NPOIN)
!
      AT = AT + DT
      IF (LT.GE.NIT.OR.AT.GT.TMAX.OR.
     &    ((TMAX-AT)/TMAX).LT.1E-15) THEN !LAST TIME STEP
        ! Set lt as the last timestep
        NIT = LT
        ENTET = .TRUE.
        CALL ENTETE(1,AT,LT)
        TOTAL_ITER=LT
      ENDIF
!
#if defined COMPAD
      CALL AD_TELEMAC2D_SUBITERATION_END
#endif
!
!=======================================================================
!
      IF(INCLUS(COUPLING,'GAIA').AND.SUSP1) THEN
!
        CALL CONFIG_CODE(6)
!
        IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING GAIA, STEP 2'
!
        CALL GAIA_STEP(
     &       LT,LEOPRD_CHARR,LISPRD,TOTAL_ITER,U,V,H,ZF,
     &       CF,CF,CF,CHESTR,CODE1,
     &       U,V,AT,VISC,DT,GAIA_CHARR,SUSP1,
     &       ROEAU,GRAV,
     &       DIRMOY,HM0,TPR5,ORBVEL,LEO,
     &       SURFROL,SURFDIS,GRCOMP=COMPLEO)
        IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM GAIA, STEP 2'
!
        UCONV_GAI%R=>SAVE_UCONV
        VCONV_GAI%R=>SAVE_VCONV
!
        CALL CONFIG_CODE(1)
!
      ENDIF
!
!
!=======================================================================
!           DIFFUSION AND SOURCE TERMS FOR K-EPSILON MODEL OR SA MODELS
!=======================================================================
!
      IF(ITURB.EQ.3) THEN
!
        IF (ENTET) CALL ENTETE(4,AT,LT)
!
! BEWARE THE MATRIX STRUCTURE (SYMMETRICAL OR NOT)
! WHEN CONSIDERING THE COUPLED SYSTEM K-E
!
        IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING KEPSIL'
        CALL KEPSIL(AK,EP,AKTILD,EPTILD,AKN,EPN,VISC,CF,U,V,H,
     &              UCONV,VCONV,KBOR,EBOR,LIMKEP%I,IELMK,IELME,
     &              CV1,CV2,TM1,BM1,BM2,CM2,TE1,TE2,NPTFR,DT,MESH,
     &              T1,T2,T3,TB,CMU,C1,C2,SIGMAK,SIGMAE,ESTAR,SCHMIT,
     &              KMIN,KMAX,EMIN,EMAX,INFOKE.AND.ENTET,MSK,MASKEL,
     &              MASKPT,S,SLVK,SLVEP,ICONVF(4),YASMH,
     &              YAFLULIM,FLULIM,YAFLULIMEBE,FLULIMEBE)
        IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM KEPSIL'
!
      ELSEIF(ITURB.EQ.6) THEN
!
        IF (ENTET) CALL ENTETE(14,AT,LT)
!
        IF (DEBUG.GT.0) WRITE(LU,*) 'CALLING SPALART_ALLMARAS'
        CALL SPALART_ALLMARAS(U, V, VISCSA, DT, NUN, NUTILD, PROPNU,
     &                        IELMNU,SLVNU,
     &                        INFONU.AND.ENTET,
     &                        MSK,MASKEL,MASKPT,NPTFR,LIMSA%I,
     &                        NUBOR,S,UCONV,VCONV,ICONVF(4),
     &                        BM1,TM1,CV1,CM2,T3,T1,T2,MESH,TB,
     &                        T4,WDIST,NUMIN,NUMAX,
     &                        YAFLULIM,FLULIM,YAFLULIMEBE,FLULIMEBE,
     &                        TE1,TE2,YASMH)
        IF(DEBUG.GT.0) WRITE(LU, *) 'BACK FROM SPALART_ALLMARAS'
      ENDIF
!
!=======================================================================
!
! 6                MASS BALANCE
!
!=======================================================================
!
! CONTROL SECTIONS
!
      IF(NCP.NE.0.AND.(ENTET.OR.CUMFLO)) THEN
        CALL FLUSEC_TELEMAC2D(U,V,H,MESH%IKLE%I,
     &                        MESH%NELMAX,MESH%NELEM,
     &                        MESH%X%R,MESH%Y%R,DT,NCP,
     &                        CTRLSC,ENTET,AT,
     &                        MSKSEC,BM1,BM2,HPROP,MESH,S,CV1,
     &                        MESH%IFABOR%I,COMFLU,CUMFLO)
      ENDIF
!
! MASS BALANCE
!
      IF(BILMAS) THEN
!
        CALL BILAN(MESH,H,T1,AT,DT,LT,TOTAL_ITER,ENTET,
     &             MASSES,MSK,MASKEL,EQUA,TE5,OPTBAN,
     &             MESH%NPTFR,FLBOR,
     &             FLUX_BOUNDARIES,NUMLIQ%I,NFRLIQ,GAMMA)
!
        IF(NTRAC.GT.0) THEN
          DO ITRAC=1,NTRAC
            CALL BILANT1(H,U,V,H,T3,T4,T5,T6,
     &                   LT,TOTAL_ITER,ENTET,MASKTR,
     &                   T%ADR(ITRAC)%P,TN%ADR(ITRAC)%P,TETAT,
     &                   MASSOU(ITRAC),MSK,MASKEL,MESH,FLUTSOR(ITRAC),
     &                   FLUTENT(ITRAC),EQUA,ITRAC)
          ENDDO
        ENDIF
!
      ENDIF
!
!=======================================================================
!                           DROGUE(S)
!=======================================================================
!
      IF(NFLOT_MAX.NE.0.AND..NOT.SPILL_MODEL) THEN
!
!       CALL PLANTE IF ALGAE AND VARIABLE TIME STEP
        IF(DTVARI.AND.ALGAE)THEN
          WRITE(LU,*) 'ERROR: ALGAE TRANSPORT NOT COMPATIBLE'
          WRITE(LU,*) ' WITH VARIABLE TIME STEP '
          CALL PLANTE(1)
          STOP
        ENDIF
!
        IF(ENTET) CALL ENTETE(12,AT,LT)
!
        IF(SPHERI) THEN
          CALL OS('X=Y/Z   ',X=UCONV,Y=UCONV,Z=MESH%COSLAT)
          CALL OS('X=Y/Z   ',X=VCONV,Y=VCONV,Z=MESH%COSLAT)
        ENDIF
!
!       ADDING AND REMOVING DROGUES
!
        IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING FLOT'
        CALL FLOT(XFLOT%R,YFLOT%R,NFLOT,NFLOT_MAX,MESH%X%R,MESH%Y%R,
     &              MESH%IKLE%I,NELEM,NELMAX,NPOIN,TAGFLO%I,CLSFLO%I,
     &            SHPFLO%R,ELTFLO%I,MESH,LT,NIT,AT)
        IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM FLOT'
!
!       MOVING THEM
!
        IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING DERIVE'
        CALL DERIVE(UCONV%R,VCONV%R,VCONV%R,DT,AT,
     &              MESH%X%R,MESH%Y%R,MESH%Y%R,
     &              MESH%IKLE%I,MESH%IFABOR%I,LT,IELM,UCONV%ELM,
     &              MESH%NDS(IELM,3),MESH%NDS(UCONV%ELM,3),
     &              NPOIN,NPOIN,
     &              NELEM,NELMAX,MESH%SURDET%R,XFLOT%R,YFLOT%R,YFLOT%R,
     &              SHPFLO%R,SHPFLO%R,TAGFLO%I,CLSFLO%I,ELTFLO%I,
     &              ELTFLO%I,NFLOT,NFLOT_MAX,MESH,
     &              IT1%I,T1%R,T2%R,T2%R,IT2%I,W1%R,W1%R,NPOIN,STOCHA,
     &              VISC,1,SVOID,0,
     &              AALGAE=ALGAE,DALGAE=DALGAE,RALGAE=RALGAE,
     &              EALGAE=EALGAE,TALGAE=TALGAE,
     &              YALGAE=YALGAE,
     &              REL_ALGAE=REL_ALGAE,TW1_ALGAE=TW1_ALGAE,
     &              TW2_ALGAE=TW2_ALGAE,A_ALGAE=A_ALGAE,
     &              ORBVEL=ORBVEL%R,
     &              AK=AK%R,EP=EP%R,H=H%R)
        IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM DERIVE'
!
!       PRINTING THEM
!
        IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING UTIMP_DROGUES'
        CALL UTIMP_DROGUES( LT,AT,NPOIN,NPOIN,
     &    XFLOT%R,YFLOT%R,YFLOT%R,TAGFLO%I,CLSFLO%I,
     &    NFLOT,NFLOT_MAX,FLOPRD,DEJA_DROGUES_UTIMP,
     &    T2D_FILES(T2DFLO),T2D_FILES(T2DBLO), MARDAT,MARTIM )
        IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM UTIMP_DROGUES'
!
        IF(SPHERI) THEN
          CALL OS('X=XY    ',X=UCONV,Y=MESH%COSLAT)
          CALL OS('X=XY    ',X=VCONV,Y=MESH%COSLAT)
        ENDIF
!
      ENDIF
!
!=======================================================================
!                        LAGRANGIAN DRIFT(S)
!=======================================================================
!
      IF(NLAG.NE.0) THEN
!
        IF (ENTET) CALL ENTETE(13,AT,LT)
!
          CALL DERLAG(UCONV%R,VCONV%R,DT,MESH%X%R,MESH%Y%R,
     &                LT,IELM,UCONV%ELM,3,NPOIN,NELEM,NELMAX,
     &                XLAG%R,YLAG%R,T1%R,T2%R,IT1%I,SHPLAG%R,
     &                DEBLAG%I,FINLAG%I,ELTLAG%I,NLAG,
     &                T7%R,T8%R,IT2%I,MESH)
!
      ENDIF
!
!=======================================================================
!                        ICEDYNAMICS
!=======================================================================
!
      IF(INCLUS(COUPLING,'KHIONE')) THEN
        IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING BORDER_ICOVER'
        CALL BORDER_ICOVER(U,V, MESH )
        IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM BORDER_ICOVER'
!        IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING DYNAMICE'
!        THIS IS LAGARNGIAN PART- TO BE INTRODUCED SOON
!        CALL DYNAMICE(UCONV%R,VCONV%R,H%R,AT,MESH%X%R,MESH%Y%R,
!     &                LT,IELM,UCONV%ELM,NPOIN,NELEM,NELMAX,
!     &                MESH,ZF%R,CHESTR%R,WINDX%R,WINDY%R,T,
!     &                IND_T,MARDAT,MARTIM,
!     &                PLUIE%R)
!        IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM DYNAMICE'
      ENDIF
!
!=======================================================================
!                     CREDIBILITY CHECKS
!                   LOOKS FOR A STEADY STATE
!=======================================================================
!
      ARRET1=.FALSE.
      IF(VERLIM) THEN
        CALL ISITOK(H%R,H%DIM1,U%R,U%DIM1,V%R,V%DIM1,NTRAC,
     &              T,T%ADR(1)%P%DIM1,
     &              MESH%X%R,MESH%Y%R,BORNES,ARRET1)
!       CORRECTION SUGGESTED BY NOEMIE DURAND (CHC-NRC) 04/01/2006
        IF(NCSIZE.GT.1) THEN
          STOP2=0
          IF(ARRET1) STOP2=1
          STOP2=P_MAX(STOP2)
          IF(STOP2.EQ.1) ARRET1=.TRUE.
        ENDIF
      ENDIF
      ARRET2=.FALSE.
      IF(STOPER) THEN
        CALL STEADY(H%R,HN%R,H%DIM1,U%R,UN%R,U%DIM1,V%R,VN%R,
     &              V%DIM1,NTRAC,T,TN,T%ADR(1)%P%DIM1,
     &              CRIPER,ARRET2)
!       CORRECTION BY NOEMIE DURAND (CHC-NRC) 04/01/2006
        IF(NCSIZE.GT.1) THEN
          STOP2=0
          IF(ARRET2) STOP2=1
          STOP2=P_MIN(STOP2)
          ARRET2=.NOT.(STOP2.EQ.0)
        ENDIF
      ENDIF
      IF(ARRET1.OR.ARRET2) THEN
        LEOPRD=1
        LISPRD=1
      ENDIF
!
      ARRET3=.FALSE.
      CALL TRAPSIG()
      IF(BREAKER) ARRET3=.TRUE.
!
      IF(ARRET1.OR.ARRET2.OR.ARRET3) THEN
        LEOPRD=1
        LISPRD=1
      ENDIF
!
!=======================================================================
!     BGL @ BAW     COUPLING WITH NESTOR
!
      IF(NESTOR) CALL NESTOR_T2D_INTERFACE(2)
!
!=======================================================================
!              REDEFINING THE ALGAE VARIABLES FOR THE NEXT
!                            TIME STEP
!=======================================================================
!
! UPDATE THE ALGAE VARIABLES AT T_0 FOR THE CALCULATIONS OF THE NEXT TIME STEP
      IF(ALGAE) THEN
        CALL OS('X=Y     ',X=U_X_AV_0,Y=U_X_AV)
        CALL OS('X=Y     ',X=U_Y_AV_0,Y=U_Y_AV)
        CALL OS('X=Y     ',X=U_Z_AV_0,Y=U_Z_AV)
        CALL OS('X=Y     ',X=K_AV_0,Y=K_AV)
        CALL OS('X=Y     ',X=EPS_AV_0,Y=EPS_AV)
        CALL OS('X=Y     ',X=U_X_0,Y=U_X)
        CALL OS('X=Y     ',X=U_Y_0,Y=U_Y)
        CALL OS('X=Y     ',X=U_Z_0,Y=U_Z)
        CALL OS('X=Y     ',X=V_X_0,Y=V_X)
        CALL OS('X=Y     ',X=V_Y_0,Y=V_Y)
        CALL OS('X=Y     ',X=V_Z_0,Y=V_Z)
      ENDIF
!
!=======================================================================
!     NOW ADVECTION SCHEME WILL BE CHANGED AND FLULIM
!     WILL NOT CORRESPOND TO IT.
!=======================================================================
!
      YAFLULIM=.FALSE.
      YAFLULIMEBE=.FALSE.
!
!=======================================================================


800   IF(PASS.EQ.1) RETURN
!
      CALL PRERES_TELEMAC2D()
!
!=======================================================================
!                      WRITES OUT THE RESTART FILE
!=======================================================================
!
      IF(PASS.EQ.-1.OR.PASS.EQ.3) THEN
!
!       OUTPUT FOR RESTART
!
        IF(RESTART_MODE.AND.T2D_FILES(T2DRST)%NAME(1:1).NE.' ') THEN
          IF(RSTPRD.NE.0) THEN
            IF(MOD(LT,RSTPRD).EQ.0) THEN
              IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING BIEF_DESIMP RESTART'
              COMPRST = COMPRST + 1
              CALL BIEF_DESIMP(T2D_FILES(T2DRST)%FMT,VARSOR,NPOIN,
     &                         T2D_FILES(T2DRST)%LU,AT,LT,1,RSTPRD,
     &                         SOREST,SORIS2,MAXVAR,TEXTE,0,0,
     &                         IIMP=.FALSE.,COMPGRAPH=COMPRST)
              IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM BIEF_DESIMP RESTART'
            ELSEIF(RESTART_RECORD.EQ.-1.AND.LT.EQ.TOTAL_ITER
     &         .OR.RESTART_RECORD.NE.-1.AND.LT.EQ.RESTART_RECORD) THEN
              COMPRST = COMPRST + 1
              IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING BIEF_DESIMP RESTART'
              CALL BIEF_DESIMP(T2D_FILES(T2DRST)%FMT,VARSOR,NPOIN,
     &                         T2D_FILES(T2DRST)%LU,AT,LT,1,LT,
     &                         SOREST,SORIS2,MAXVAR,TEXTE,0,0,
     &                         IIMP=.FALSE.,COMPGRAPH=COMPRST)
              IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM BIEF_DESIMP RESTART'
            ENDIF
          ELSE
            IF(RESTART_RECORD.EQ.-1.AND.LT.EQ.TOTAL_ITER
     &     .OR.RESTART_RECORD.NE.-1.AND.LT.EQ.RESTART_RECORD) THEN
              COMPRST = COMPRST + 1
              IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING BIEF_DESIMP RESTART'
              CALL BIEF_DESIMP(T2D_FILES(T2DRST)%FMT,VARSOR,NPOIN,
     &                         T2D_FILES(T2DRST)%LU,AT,LT,1,LT,
     &                         SOREST,SORIS2,MAXVAR,TEXTE,0,0,
     &                         IIMP=.FALSE.,COMPGRAPH=COMPRST)
              IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM BIEF_DESIMP RESTART'
            ENDIF
          ENDIF
        ENDIF
      ENDIF

      IF (PASS.EQ.3) RETURN
!
!=======================================================================
!                      WRITES OUT THE RESULTS
!=======================================================================
!
!     COMPUTATION OF COMPLEO OUTSIDE PRERES_TELEMAC2D
      CALL CALC_COMPLEO()
!
      ! Keeping in memory the value of leoprd as it will be
      ! set to 1 by preres_telemac2d on the last time step
      OLD_LEOPRD = LEOPRD
!
!     TIME SERIES FILES
      IF(YAHIST) THEN
        CALL OUTHIST('T2D001',T2D_FILES(T2DHI1),AT,NPOIN,1,MAXVAR,
     &               SORLEO,VARSOR)
        CALL OUTHIST('T2D002',T2D_FILES(T2DHI2),AT,NPOIN,1,MAXVAR,
     &               SORLEO,VARSOR)
      ENDIF
!
      IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING BIEF_DESIMP',LEO, LT, AT
      CALL BIEF_DESIMP(T2D_FILES(T2DRES)%FMT,VARSOR,
     &        NPOIN,T2D_FILES(T2DRES)%LU,AT,LT,
     &        LISPRD,OLD_LEOPRD,
     &        SORLEO,SORIMP,MAXVAR,TEXTE,PTINIG,PTINIL,
     &        IIMP=IMP,ILEO=LEO,COMPGRAPH=COMPLEO)
      IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM BIEF_DESIMP',LEO
!
      IF(INCLUS(COUPLING,'KHIONE')) THEN
        IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING OUTPUT_KHIONE'
        CALL OUTPUT_KHIONE(
     &    TITCAS,        ! TITLE
     &    NPOIN,         ! LOCAL NUMBER OF POINTS
     &    AT,LT,         ! TIME AND TIME NUMBER
     &    MESH,
     &    VARSOR,        ! POINTERS TO TELEMAC VARIABLES
     &    MARDAT,        ! START DATE
     &    MARTIM,        ! START TIME
     &    .FALSE.,       ! WHETHER TO WRITE THE FILE HEADER
     &    .FALSE.,       ! WHETHER TO WRITE THE FILE MESH
     &    .TRUE.,        ! WHETEHR TO WRITE THE VARIABLES AT AT
     &    T)
        IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM OUTPUT_KHIONE'
      ENDIF
!
!
      IF(INCLUS(COUPLING,'DELWAQ')) THEN
!
        CALL OS('X=Y     ',X=T3 ,Y=H )
!
!       NOTE: FLODEL IS DONE IN CORRECTION_DEPTH_2D
!
        IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING TEL4DELWAQ'
        CALL TEL4DELWAQ(MESH%NPOIN,MESH%NPOIN,MESH%NSEG,
     &               MESH%IKLE%I,MESH%ELTSEG%I,MESH%GLOSEG%I,
     &               MESH%GLOSEG%DIM1,
     &               MESH%X%R,MESH%Y%R,MESH%NPTFR,LIHBOR%I,
     &               MESH%NBOR%I,1,AT,DT,LT,NIT,T3%R,HPROP%R,T3%R,
     &               UDEL%R,VDEL%R,T%ADR(MAX(IND_S,1))%P%R,
     &               T%ADR(MAX(IND_T,1))%P%R,
     &               VISC%R,TITCAS,T2D_FILES(T2DGEO)%NAME,
     &               T2D_FILES(T2DCLI)%NAME,WAQPRD,
     &               T2DDL1,T2DDL2,T2DDL3,T2DDL5,T2DDL6,T2DDL7,
     &               T2DL11,T2DDL4,T2DDL8,T2DDL9,T2DL10,
     &               ENTET,NELEM,SALI_DEL,
     &               TEMP_DEL,VELO_DEL,DIFF_DEL,
     &               MARDAT,MARTIM,FLODEL%R,
     &               V2DPAR%R,MESH%KNOLG%I,T2D_FILES)
        IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM TEL4DELWAQ'
!
      ENDIF
!
!     OPTIONAL USER OUTPUT (COURTESY JACEK JANKOWSKI, BAW)
      IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING UTIMP_TELEMAC2D'
      CALL UTIMP_TELEMAC2D(LT,AT,PTINIG,LEOPRD,PTINIL,LISPRD)
      IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM UTIMP_TELEMAC2D'
!
!=======================================================================
!              COMPARISON AGAINST A REFERENCE FILE
!=======================================================================
!
!     THE VALIDA SUBROUTINE FROM THE BIEF LIBRARY IS STANDARD.
!     IT CAN BE MODIFIED BY THE USER FOR THEIR PARTICULAR CASE.
!     BUT THE CALL TO THE SUBROUTINE MUST STAY IN THE TIME LOOP.
!
      IF(VALID) THEN
        IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING BIEF_VALIDA'
        CALL BIEF_VALIDA(TB,TEXTPR,
     &                   T2D_FILES(T2DREF)%LU,T2D_FILES(T2DREF)%FMT,
     &                   VARSOR,TEXTE,
     &                   T2D_FILES(T2DRES)%LU,T2D_FILES(T2DRES)%FMT,
     &                   MAXVAR,NPOIN,LT,TOTAL_ITER,ALIRE)
        IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM BIEF_VALIDA'
      ENDIF
!
!=======================================================================
!
!  NEAT (PROGRAMMED) STOP OF THE MODEL:
!
      IF(ARRET1) THEN
        WRITE(LU,*)
        WRITE(LU,*) 'LIMIT VALUES TRESPASSED, TELEMAC-2D IS STOPPED'
        WRITE(LU,*)
        RETURN
      ENDIF
      IF(ARRET2) THEN
        WRITE(LU,*)
        WRITE(LU,*) 'STEADY STATE REACHED, TELEMAC-2D IS STOPPED'
        WRITE(LU,*)
        RETURN
      ENDIF
      IF(ARRET3) THEN
        CALL ENTETE(1,AT,LT)
        WRITE(LU,*)
        WRITE(LU,*) 'TELEMAC-2D CHECKPOINTED BY THE USER'
        WRITE(LU,*) 'USING SIGNAL ',SIGUSR1
        WRITE(LU,*)
        RETURN
      ENDIF
!
!-----------------------------------------------------------------------
!
#if defined COMPAD
      CALL AD_TELEMAC2D_TIMESTEP_END
#endif
!
! 700: TIME LOOP
!
      ! Work around for finite volume with api
      IF(PASS.GE.2.AND.LT.LT.NIT) THEN
        GOTO 666
      ENDIF
      IF(LT.LT.NIT) GO TO 700
!
!=======================================================================
!
! :                 /* END OF THE LOOP IN TIME */
!
!=======================================================================
!
      IF(PASS.EQ.-1) THEN
        IF(LISTIN) WRITE(LU,19)
19      FORMAT(/,1X,'END OF TIME LOOP',////)
      ENDIF
!
!-----------------------------------------------------------------------
!
#if defined COMPAD
      CALL AD_TELEMAC2D_END
#endif
!
!-----------------------------------------------------------------------
!
      RETURN
      END
