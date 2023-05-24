! ASUMPPTIONS:
!  MEAN WAVE DIRETION NEEDS TO BE AVAILABLE FROM TOMAWAC (DIRMOY_TEL)
!  MEAN? WAVE PERIOD NEEDS TO BE AVAILABLE FROM TOMAWAC
! DISSIPATION (ONLY DUE TO DEPH INDUCED BREAKING NEEDS TO BE AVAILABLE\
! Wave current interaction is not yet taken into account
! Note that we calculate the "kinematic surface roller energy" (so energy divided by RHO). Unit is m3/s2



      MODULE SURFACE_ROLLER

      USE BIEF
      USE DECLARATIONS_SPECIAL

      IMPLICIT NONE
      TYPE(BIEF_OBJ), TARGET :: FROL, FROL_OLD,CROLY,CROLX, DISSIP_ROL
      DOUBLE PRECISION, TARGET, ALLOCATABLE, DIMENSION(:) :: CROL, &
     & SIN_DIR,COS_DIR, FREQ_ROL, DIR_ROL


      ! FOR PROPAGATION
      TYPE(BIEF_OBJ) ::      SHPROL
      INTEGER, ALLOCATABLE, DIMENSION(:) :: ELTROL, ETAROL
      INTEGER, ALLOCATABLE, DIMENSION(:,:) :: ITR_ROL
      INTEGER, ALLOCATABLE, DIMENSION(:) :: ISUBROL


      DOUBLE PRECISION :: DTROL


      LOGICAL :: DEBUG_SR = .FALSE.

      PRIVATE

      PUBLIC :: INIT_SURF_ROL,END_SURF_ROL, CALC_SURF_ROL, &
       & RAD_STRESS_SURF_ROL, FROL, POSTPROC_SURF_ROL, DISSIP_ROL

      SAVE

      CONTAINS


!***********************************************************************

!                   *****************************
                    SUBROUTINE INIT_SURF_ROL()
!                   *****************************
!

!
!***********************************************************************
! TOMAWAC
!***********************************************************************
!
!>@brief DEALLOCATE VARIABLES FOR SURFACE ROLLERS
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param[in,out] CF     Quadratic friction coefficient
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_TOMAWAC
      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: IERR, I, ip
!
!-----------------------------------------------------------------------


      !COMPATIBILTY CHECKS

      DEBUG_SR = (DEBUG.GT.0)
      IF (DEBUG_SR) THEN
         WRITE (LU,*) 'START INIT_SURF_ROL'
      ENDIF


      IF (SBREK.EQ.10) THEN
         WRITE (LU,*) 'SURFACE ROLLERS DO NOT WORK YET WITH: '
         WRITE (LU,*) 'DEPTH-INDUCED BREAKING DISSIPATION = 10'
         CALL PLANTE(1)
      ENDIF

      DTROL = DT/DBLE(SUBSTEP_SURFROL)

      CALL BIEF_ALLVEC(1,FROL ,'FROL  ',IELM2 , 1 , 2 ,MESH)
      CALL BIEF_ALLVEC(1,DISSIP_ROL ,'DISROL  ',IELM2 , 1 , 2 ,MESH)
      CALL BIEF_ALLVEC(1,FROL_OLD ,'FROLOL',IELM2 , 1 , 2 ,MESH)
      CALL BIEF_ALLVEC(1,CROLX ,'CROLX ',IELM2 , 1 , 2 ,MESH)
      CALL BIEF_ALLVEC(1,CROLY ,'CROLY ',IELM2 , 1 , 2 ,MESH)
      CALL BIEF_ALLVEC(1,SHPROL ,'SHPROL',IELM2 , 3 , 2 ,MESH)

      !MEMORY FOR CHARACTERISTICS
      ALLOCATE(ELTROL(NPOIN2),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'INIT_SURF_ROL:ELTROL')
      ALLOCATE(ETAROL(NPOIN2),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'INIT_SURF_ROL:ETAROL')
      ALLOCATE(ITR_ROL(NPOIN2,3),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'INIT_SURF_ROL:ITR01')
      ALLOCATE(ISUBROL(NPOIN2),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'INIT_SURF_ROL:ISUBROL')



      ! MEMORY ALLOCATION
      ALLOCATE(FREQ_ROL(NPOIN2),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'INIT_SURF_ROL:FREQ_ROL')
      ALLOCATE(DIR_ROL(NPOIN2),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'INIT_SURF_ROL:DIR_ROL')

      ALLOCATE(CROL(NPOIN2),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'INIT_SURF_ROL:CROL')
      ALLOCATE(COS_DIR(NPOIN2),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'INIT_SURF_ROL:COS_DIR')
      ALLOCATE(SIN_DIR(NPOIN2),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'INIT_SURF_ROL:SIN_DIR')

      !INITIAL CONDITIONS
      CALL OS('X=0     ',X=FROL)
      CALL OS('X=0     ',X=FROL_OLD)
      CALL OS('X=0     ',X=DISSIP_ROL)
      
      IF (DEBUG_SR) THEN
         WRITE (LU,*) 'END INIT_SURF_ROL'
      ENDIF

!
!-----------------------------------------------------------------------
!
      RETURN
      END
!***********************************************************************

!                   *****************************
                    SUBROUTINE CALC_SURF_ROL()
!                   *****************************
!

!
!***********************************************************************
! TOMAWAC
!***********************************************************************
!
!>@brief CALCULATION OF SURFACE ROLLERS
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_TOMAWAC
      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: I
!
!-----------------------------------------------------------------------

      IF (SURF_ROL) THEN

          IF (DEBUG_SR) THEN
            WRITE (LU,*) 'START CALC_SURF_ROL'
          ENDIF

          !DO SUBSTEPS FOR CALCULATION OF SURFACE ROLLERS

          CALL PREPO_SURF_ROL()
          DO I = 1, SUBSTEP_SURFROL
              CALL PROPA_SURF_ROL
              CALL SOURCE_SURF_ROL
              CALL OS('X=Y     ',X=FROL_OLD,Y=FROL)
          ENDDO


          IF (DEBUG_SR) THEN
            WRITE (LU,*) 'END CALC_SURF_ROL'
          ENDIF
      ENDIF


!
!-----------------------------------------------------------------------
!
      RETURN
      END




 !***********************************************************************

!                   *****************************
                    SUBROUTINE BORD_SURF_ROL(F_SURFROL)
!                   *****************************
!

!
!***********************************************************************
! TOMAWAC
!***********************************************************************
!
!>@brief BOUNDARY CONDITIONS FOR OF SURFACE ROLLERS
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param[in,out] CF     Quadratic friction coefficient
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_TOMAWAC
      USE INTERFACE_PARALLEL
      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
      TYPE(BIEF_OBJ), INTENT(INOUT)   :: F_SURFROL

!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, PARAMETER :: OBC_TYPE = 0
      INTEGER :: IPTFR, IPOIN, IDP, IELEM, IP
      DOUBLE PRECISION, POINTER, DIMENSION(:) :: TMP
      INTEGER, POINTER, DIMENSION(:) :: NR_TMP,MASK
      INTEGER, POINTER, DIMENSION(:,:) :: IKLE

!
!-----------------------------------------------------------------------



      IF (DEBUG_SR) THEN
        WRITE (LU,*) 'START BORD_SURF_ROL'
      ENDIF

      !EXAMPLE 0: DO NOTHING
      SELECT CASE (OBC_TYPE)
          CASE (0)
             RETURN
      !EXAMPLE 1: SET VALUE ON BOUNDARY TO AVERAGE OF SURROUNDING NODES (KIND OF STUPID NEUMANN BOUNDARY)
          CASE (1)
             TMP=>TRA35
             TMP = 0.0D0
             NR_TMP=>ITR31
             NR_TMP =0
             MASK=>ITR32
             MASK = 0
             DO IPTFR=1,NPTFR
                IPOIN = MESH%NBOR%I(IPTFR)
                MASK(IPOIN)=IPTFR
             ENDDO
             IKLE(1:NELEM2,1:3)=>MESH%IKLE%I
             DO IELEM=1,NELEM2
               DO IDP =1,3
                 IP = IKLE(IELEM,IDP)
                 IF(MASK(IP).GT.0) THEN
                    TMP(IPTFR) = TMP(IP)+F_SURFROL%R(IP)
                    NR_TMP(IPTFR) = NR_TMP(IPTFR)+1
                 ENDIF
               ENDDO
             ENDDO
             IF (NCSIZE.GT.1) THEN
               DO IPTFR=1,NPTFR
                NR_TMP(IPTFR) =P_SUM(NR_TMP(IPTFR))
                TMP(IPTFR)    =P_SUM(TMP(IPTFR))
               ENDDO
               !todo. optimize using p_isum_array and p_dsun_arrray (which does not exist)
             ENDIF

             DO IPTFR=1,NPTFR
               IPOIN = MESH%NBOR%I(IPTFR)
               F_SURFROL%R(IPOIN) = TMP(IPTFR)/DBLE(NR_TMP(IPTFR))
             ENDDO

      !EXAMPLE 2: SET SURFACE ROLLERS TO ZERO
         CASE(2)
             DO IPTFR=1,NPTFR
               IPOIN = MESH%NBOR%I(IPTFR)
               F_SURFROL%R(IPOIN) = 0.0D0
             ENDDO
      CASE DEFAULT
        WRITE (LU,*) 'UNKNOWN OPTION FOR SURFACE ROLLER BOUNDARY CONDITION'
        CALL PLANTE(1)
      END SELECT



      IF (DEBUG_SR) THEN
        WRITE (LU,*) 'END BORD_SURF_ROL'
      ENDIF




!
!-----------------------------------------------------------------------
!
      RETURN
      END




!***********************************************************************

!***********************************************************************

!                   *****************************
                    SUBROUTINE PREPO_SURF_ROL()
!                   *****************************
!

!
!***********************************************************************
! TOMAWAC
!***********************************************************************
!
!>@brief ADVECTION OF SURFACE ROLLERS
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param[in,out] CF     Quadratic friction coefficient
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_TOMAWAC
      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: IPOIN2
      DOUBLE PRECISION :: K,TMP
      DOUBLE PRECISION, PARAMETER :: ALPHA_HEDGES = 0.5D0

      !EMPTY DATA TYPES


!
!-----------------------------------------------------------------------

      IF (SURF_ROL) THEN

            IF (DEBUG_SR) THEN
              WRITE (LU,*) 'START PREPO_SURF_ROL'
            ENDIF

          !CALCULATE WAVE DIRECTIONS AND FREQUENCY FROM SPECTRUM
          !note that no transfer to absoulte frequency is done. So wave-current interaction may not be taken into account correctly

!           CALL FPREAD(FREQ_ROL, F,NF, NDIRE, NPOIN2, 5.D0)
!           CALL FREM01(FREQ_ROL, F,NF, NDIRE, NPOIN2)
           CALL FREMOY(FREQ_ROL, F,NF, NDIRE, NPOIN2)
!it seems that this does not matter much!
!so maybe best to be consistent
! or add a keyword

           CALL TETMOY(DIR_ROL, F, NDIRE,NF,NPOIN2)

!To substitute H, the dependency of the shallow water wave propagation speed on the wave height
!(amplitude dispersion) is exploited using an empirical predictor similar to the one proposed by Hedges (1976) for the nonlinear shallow water phase speed
!assumed that relation works on Hrms.

          CALL TOTNRJ(VARIAN, F, NF, NDIRE, NPOIN2)

          !CALCULATE WAVE VELOCITIES (C=OMEGA/K)
          DO IPOIN2=1,NPOIN2
             TMP = 2.0D0*ALPHA_HEDGES*SQRT(2.0D0*MAX(VARIAN(IPOIN2),0.0D0))
             CALL WNSCOU(K  , FREQ_ROL(IPOIN2)  , DEPTH(IPOIN2)+TMP)
             CROL(IPOIN2) =  DEUPI*FREQ_ROL(IPOIN2)/K
          ENDDO

          !APPLY WAVE DIRECTIONS
          DO IPOIN2=1,NPOIN2
              COS_DIR(IPOIN2) = COS(DIR_ROL(IPOIN2))
          ENDDO
          DO IPOIN2=1,NPOIN2
              SIN_DIR(IPOIN2) = SIN(DIR_ROL(IPOIN2))
          ENDDO

          !note that the sin and cos, are chosen such that there is an implicit convertion 
          ! from the nautical directions in TOMAWAC to cartesian ones for the surface rolles
          DO IPOIN2=1,NPOIN2
              CROLX%R(IPOIN2) = CROL(IPOIN2)*SIN_DIR(IPOIN2)
          ENDDO
          DO IPOIN2=1,NPOIN2
              CROLY%R(IPOIN2) = CROL(IPOIN2)*COS_DIR(IPOIN2)
          ENDDO

          !wetting drying
          DO IPOIN2=1,NPOIN2
              IF(DEPTH(IPOIN2).LT.PROMIN) THEN
                  CROLX%R(IPOIN2)=0.0D0
                  CROLY%R(IPOIN2)=0.0D0
              ENDIF
          ENDDO

          IF (DEBUG_SR) THEN
            WRITE (LU,*) 'END PREPO_SURF_ROL'
          ENDIF

      ENDIF


!
!-----------------------------------------------------------------------
!
      RETURN
      END




!***********************************************************************

!                   *****************************
                    SUBROUTINE PROPA_SURF_ROL()
!                   *****************************
!

!
!***********************************************************************
! TOMAWAC
!***********************************************************************
!
!>@brief ADVECTION OF SURFACE ROLLERS
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_TOMAWAC
      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!

      !EMPTY DATA TYPES
      TYPE(BIEF_OBJ) :: BID
      TYPE(SLVCFG) :: SLVBID

!
!-----------------------------------------------------------------------

      IF (SURF_ROL) THEN

       IF (DEBUG_SR) THEN
         WRITE (LU,*) 'START PROPA_SURF_ROL'
       ENDIF

       !SET BOUNDARY CONDITIONS
       CALL BORD_SURF_ROL(FROL_OLD)

       !CALL CHARACTERISTIC METHOD FOR PROPAGATION
       CALL CHARAC(                                 &
          ! ZERO VARIABLES TOP ADVECT
     &            FROL_OLD,FROL,1,  &
                  !ADVECTION VELOCITIES; NEW NUMBERING
     &            CROLX,CROLY,                        &
                  !NOT USED
     &            BID,BID,BID,BID,              &
                  !NOW IN 2D
     &            DTROL,MESH%IFABOR,IELM2,             &
                  !NEW NUMBERING
     &            NPOIN2,1,1,1,.FALSE.,SHPROL,      &
                  ! NOT USED SO USE FIRST ONE
     &            BID,BID,TB,   &
                  ! NEW NUMBERING; ARRIVING ELEMENT
     &            ELTROL,                            &
                  !NOT USED
     &            ETAROL,ETAROL,                      &
                  !INTEGER WORK ARRAY
     &            ITR_ROL(1:NPOIN2,1),                &
                  !ARRIVAL SUB-DOMAIN(WAS ALREADY 2D)
     &            ISUBROL,                           &
     &            ITR_ROL(1:NPOIN2,2),MESH,NELEM2,NELEM2,&
     &            MESH%IKLE,                        &
     &            MESH%SURDET,                      &
                  !FOR WEAK CHAR; NOT USED
     &            BID,BID,SLVBID,0.D0,.FALSE.,3,BID,1, &
!                 A POSTERIORI INTERPOLATION
     &            .FALSE.,                           &
!                 AND PERIODICITY
     &            .FALSE.)

          IF (DEBUG_SR) THEN
            WRITE (LU,*) 'END PROPA_SURF_ROL'
          ENDIF
      ENDIF


!
!-----------------------------------------------------------------------
!
      RETURN
      END



!***********************************************************************

!                   *****************************
                    SUBROUTINE SOURCE_SURF_ROL()
!                   *****************************
!

!
!***********************************************************************
! TOMAWAC
!***********************************************************************
!
!>@brief SOURCE AND SINK TERMS FOR SURFACE ROLLERS
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param[in,out] CF     Quadratic friction coefficient
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_TOMAWAC
      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: IPOIN2
      DOUBLE PRECISION :: COEF, COEFDT
      DOUBLE PRECISION, PARAMETER :: VERY_SMALL = 1.0D-8
!
!-----------------------------------------------------------------------

      IF (SURF_ROL) THEN

          IF (DEBUG_SR) THEN
            WRITE (LU,*) 'START SOURCE_SURF_ROL'
          ENDIF


      COEF = 2.0D0*GRAVIT*BETA_S_SURFROL/BETA_2_SURFROL
      COEFDT = COEF*DTROL

      !UPDATE BREKAING ENERGY
      !SCHEME: E(N+1)-E(N) = DT*(SOURCE(N)-SINK(N+1))
      !EXPLICIT SOURCE
      !IMPLICIT SINK

      ! NOTE THAT DISSIP_BREAK IS NEGATIVE. THEREFORE A MINUS SIGN IS NEEDED
      ! Also note that (due to roundoff error?), the maxz is needed to prevent very small negative values (1e-19)
          DO IPOIN2=1,NPOIN2
             FROL%R(IPOIN2) =  MAX((FROL%R(IPOIN2) - DTROL*GRAVIT*DISSIP_BREAK%R(IPOIN2))/ &
         &    (1.0D0+COEFDT/MAX(CROL(IPOIN2),VERY_SMALL)),0.0D0)
             DISSIP_ROL%R(IPOIN2) = COEF*FROL%R(IPOIN2)/MAX(CROL(IPOIN2),VERY_SMALL)
          ENDDO

          IF (DEBUG_SR) THEN
            WRITE (LU,*) 'END SOURCE_SURF_ROL'
          ENDIF


      ENDIF


!
!-----------------------------------------------------------------------
!
      RETURN
      END

!***********************************************************************

!                   *****************************
                    SUBROUTINE RAD_STRESS_SURF_ROL (SXX,SXY,SYY,NPOIN2)
!                   *****************************
!

!
!***********************************************************************
! TOMAWAC
!***********************************************************************
!
!>@brief RADIATION STRESS DUE TO SURFACE ROLLERS
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param[in,out] SXX    xx-component of radiation stress
!>@param[in,out] SXY    xy-component of radiation stress
!>@param[in,out] SYY    yy-component of radiation stress
!>@param[in]  NPOIN2    Number of points in the mesh
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPOIN2
      DOUBLE PRECISION, DIMENSION(NPOIN2), INTENT(INOUT) :: SXX,SXY,SYY
!
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: IPOIN2
      DOUBLE PRECISION, PARAMETER :: VERY_SMALL = 1.0D-8
!
!-----------------------------------------------------------------------


      IF (DEBUG_SR) THEN
        WRITE (LU,*) 'START RAD_STRESS_SURF_ROL'
      ENDIF

      DO IPOIN2 = 1,NPOIN2
         SXX(IPOIN2) =  SXX(IPOIN2) + FROL%R(IPOIN2)*COS_DIR(IPOIN2)**2
         SXY(IPOIN2) =  SXY(IPOIN2) + FROL%R(IPOIN2)*COS_DIR(IPOIN2)*SIN_DIR(IPOIN2)
         SYY(IPOIN2) =  SYY(IPOIN2) + FROL%R(IPOIN2)*SIN_DIR(IPOIN2)**2
      ENDDO

      IF (DEBUG_SR) THEN
        WRITE (LU,*) 'END RAD_STRESS_SURF_ROL'
      ENDIF


!
!-----------------------------------------------------------------------
!
      RETURN
      END
!***********************************************************************

!                   *****************************
                    SUBROUTINE POSTPROC_SURF_ROL
!                   *****************************
!

!
!***********************************************************************
! TOMAWAC
!***********************************************************************
!
!>@brief POSTPROCESSING SURFACE ROLLERS
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_TOMAWAC
      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: IPOIN2
      DOUBLE PRECISION, PARAMETER :: VERY_SMALL = 1.0D-8
!
!-----------------------------------------------------------------------


      IF (DEBUG_SR) THEN
        WRITE (LU,*) 'START POSTPROC_SURF_ROL'
      ENDIF

      DO IPOIN2 = 1,NPOIN2
         CPL_WAC_DATA%SURFROL_TEL%R(IPOIN2)=FROL%R(IPOIN2)
      ENDDO
      DO IPOIN2 = 1,NPOIN2
         CPL_WAC_DATA%SURFDIS_TEL%R(IPOIN2)=DISSIP_ROL%R(IPOIN2)
      ENDDO


      IF (DEBUG_SR) THEN
        WRITE (LU,*) 'END POSTPROC_SURF_ROL'
      ENDIF


!
!-----------------------------------------------------------------------
!
      RETURN
      END


!***********************************************************************




!                   *****************************
                    SUBROUTINE END_SURF_ROL()
!                   *****************************
!

!
!***********************************************************************
! TOMAWAC
!***********************************************************************
!
!>@brief DEALLOCATE VARIABLES FOR SURFACE ROLLERS
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_TOMAWAC
      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: IERR
!
!-----------------------------------------------------------------------

      CALL  BIEF_DEALLVEC(FROL)
      CALL  BIEF_DEALLVEC(FROL_OLD)
      CALL  BIEF_DEALLVEC(CROLX)
      CALL  BIEF_DEALLVEC(CROLY)
      CALL  BIEF_DEALLVEC(SHPROL)
      CALL  BIEF_DEALLVEC(DISSIP_ROL)

      DEALLOCATE(ELTROL, STAT=IERR)
      DEALLOCATE(ETAROL, STAT=IERR)
      DEALLOCATE(ITR_ROL, STAT=IERR)
      DEALLOCATE(ISUBROL, STAT=IERR)

      DEALLOCATE(FREQ_ROL, STAT=IERR)
      DEALLOCATE(DIR_ROL, STAT=IERR)
      DEALLOCATE(CROL, STAT=IERR)
      DEALLOCATE(COS_DIR, STAT=IERR)
      DEALLOCATE(SIN_DIR, STAT=IERR)

      !TODO: ADD  CHECK?
!
!-----------------------------------------------------------------------
!
      RETURN
      END

!***********************************************************************

      END MODULE