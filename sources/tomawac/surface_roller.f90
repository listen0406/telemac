! ASUMPPTIONS:
!  MEAN WAVE DIRETION NEEDS TO BE AVAILABLE FORM TOMAWAC (DIRMOY_TEL)
!  MEAN? WAV EPERIOD NEEDS TO BE AVAILABLE FORM TOMAWAC    (FOR NOW PEAK PERIOD: TPR5_TEL)
! DISSIPATION (ONLY DUE TO DEPH INDUCED BREAKING NEEDSA TO BE AVAILABLE


      MODULE SURFACE_ROLLER

      USE BIEF
      USE DECLARATIONS_SPECIAL
      
      IMPLICIT NONE
      TYPE(BIEF_OBJ), TARGET :: FROL, FROL_OLD,CROLY,CROLX
      DOUBLE PRECISION, TARGET, ALLOCATABLE, DIMENSION(:) :: CROL, &
     & TAUX_ROL,TAUY_ROL, SIN_DIR,COS_DIR, DISSIP_ROL, &
     & FREQ_ROL, DIR_ROL


      ! FOR PROPAGATION
      TYPE(BIEF_OBJ) ::      SHPROL
      INTEGER, ALLOCATABLE, DIMENSION(:) :: ELTROL, ETAROL
      INTEGER, ALLOCATABLE, DIMENSION(:,:) :: ITR_ROL
      INTEGER, ALLOCATABLE, DIMENSION(:) :: ISUBROL


      DOUBLE PRECISION :: DTROL

      ! TO DECLARATIONS_TOMAWAC + CAS FILE
      LOGICAL :: DEBUG_SR = .FALSE.
      LOGICAL :: SURF_ROL
      DOUBLE PRECISION,PARAMETER :: BETA_S = 0.1D0
      DOUBLE PRECISION,PARAMETER :: BETA_2 = 1.0D0
      INTEGER,PARAMETER :: NR_SUBSTEP   = 1

      PRIVATE

      PUBLIC :: INIT_SURF_ROL,END_SURF_ROL, CALC_SURF_ROL, &
       & RAD_STRESS_SURF_ROL, SURF_ROL, HS_SURF_ROL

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
      INTEGER :: IERR
!
!-----------------------------------------------------------------------

      IF (SURF_ROL) THEN
          !COMPATIBILTY CHECKS

          DEBUG_SR = (DEBUG.GT.0)
          IF (DEBUG_SR) THEN
             WRITE (LU,*) 'START INIT_SURF_ROL'
          ENDIF


          IF (SBREK.NE.10) THEN
             WRITE (LU,*) 'SURFACE ROLLERS ONLY WORK WITH: '
             WRITE (LU,*) 'DEPTH-INDUCED BREAKING DISSIPATION = 10'
             CALL PLANTE(1)
          ENDIF
          
          !STILL THINK WHAT THE CORRECT TIME STEP IS
          DTROL = DT/DBLE(NR_SUBSTEP)

          CALL BIEF_ALLVEC(1,FROL ,'FROL  ',IELM2 , 1 , 2 ,MESH)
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

          ALLOCATE(DISSIP_ROL(NPOIN2),STAT=IERR)
          CALL CHECK_ALLOCATE(IERR,'INIT_SURF_ROL:DISSIP_ROL')
          ALLOCATE(CROL(NPOIN2),STAT=IERR)
          CALL CHECK_ALLOCATE(IERR,'INIT_SURF_ROL:CROL')
          ALLOCATE(TAUX_ROL(NPOIN2),STAT=IERR)
          CALL CHECK_ALLOCATE(IERR,'INIT_SURF_ROL:TAUX_ROL')
          TAUX_ROL = 0.0D0
          ALLOCATE(TAUY_ROL(NPOIN2),STAT=IERR)
          CALL CHECK_ALLOCATE(IERR,'INIT_SURF_ROL:TAUY_ROL')
          TAUY_ROL = 0.0D0
          ALLOCATE(COS_DIR(NPOIN2),STAT=IERR)
          CALL CHECK_ALLOCATE(IERR,'INIT_SURF_ROL:COS_DIR')
          ALLOCATE(SIN_DIR(NPOIN2),STAT=IERR)
          CALL CHECK_ALLOCATE(IERR,'INIT_SURF_ROL:SIN_DIR')

          !INITIAL CONDITIONS
          CALL OS('X=0     ',X=FROL)
          CALL OS('X=0     ',X=FROL_OLD)

          !ADD  DISSIPATION AND FROL TO OUTPUT (DEBUG_SRGING ONLY)
          ! TODO: ADD TO STANDARD OUTPUT (IF NEEDED)
          IF (NPRIV.GT.0) THEN
             SPRIVE%R(1:NPOIN2)=>FROL%R
             NAMES_PRIVE(1) = 'SURFACE ROLLER EM3/S2           '
          ENDIF
          IF (NPRIV.GT.1) THEN
             SPRIVE%R(NPOIN2+1:2*NPOIN2)=>DISSIP_BREAK%R
             NAMES_PRIVE(2) = 'BREAKER DISSIP  M2/S            '
          ENDIF

          IF (DEBUG_SR) THEN
             WRITE (LU,*) 'END INIT_SURF_ROL'
          ENDIF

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
          DO I = 1, NR_SUBSTEP
              CALL PROPA_SURF_ROL
              CALL SOURCE_SURF_ROL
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
      DOUBLE PRECISION :: K

      !EMPTY DATA TYPES


!
!-----------------------------------------------------------------------

      IF (SURF_ROL) THEN

            IF (DEBUG_SR) THEN
              WRITE (LU,*) 'START PREPO_SURF_ROL'
            ENDIF
    
    
          !CALCULATE WAVE DIRECTIONS AND FREQEUNCY FROM SPECTRUM
          
           CALL FPREAD(FREQ_ROL, TSTOT,NF, NDIRE, NPOIN2, 5.D0)
    
           !TODO CHCK CONVENTION (CARTESIAN OR NAUTICAL)
           CALL TETMOY(DIR_ROL, TSTOT, NDIRE,NF,NPOIN2)
    
    
          !CALCULATE WAVE VELOCITIES (C=K/F)
          DO IPOIN2=1,NPOIN2
             CALL WNSCOU(K  , FREQ_ROL(IPOIN2)  , DEPTH(IPOIN2) )
             CROL(IPOIN2) =  K/FREQ_ROL(IPOIN2)
          ENDDO
    
          !APPLY WAVE DIRECTIONS
          DO IPOIN2=1,NPOIN2
              COS_DIR(IPOIN2) = COS(DIR_ROL(IPOIN2))
          ENDDO
          DO IPOIN2=1,NPOIN2
              SIN_DIR(IPOIN2) = SIN(DIR_ROL(IPOIN2))
          ENDDO
    
          DO IPOIN2=1,NPOIN2
              CROLX%R(IPOIN2) = CROL(IPOIN2)*COS_DIR(IPOIN2)
          ENDDO
          DO IPOIN2=1,NPOIN2
              CROLY%R(IPOIN2) = CROL(IPOIN2)*SIN_DIR(IPOIN2)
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

      !EMPTY DATA TYPES
      TYPE(BIEF_OBJ) :: BID
      TYPE(SLVCFG) :: SLVBID

!
!-----------------------------------------------------------------------

      IF (SURF_ROL) THEN

          IF (DEBUG_SR) THEN
            WRITE (LU,*) 'START PROPA_SURF_ROL'
          ENDIF


      !TODO: BOUNDARY CONDITIONS (FROL = 0)

      !CALL CHARACTERISTIC METHOD FOR PROPAGATION

      !TODO, CHECK THAT DRY POINTS ARE TAKEN INTO ACCOUNT

       CALL CHARAC(                                 &
          ! ZERO VARIABLES TOP ADVECT
     &            FROL,FROL_OLD,1,  &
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


      COEF = 2.0D0*GRAVIT*BETA_S/BETA_2
      COEFDT = COEF*DTROL

      !UPDATE BREKAING ENERGY
      !SCHEME: E(N+1)-E(N) = DT*(SOURCE(N)-SINK(N+1))
      !EXPLICIT SOURCE
      !IMPLICIT SINK

      ! NOTE THAT DISSIP_BREAK IS NEGATIVE. THEREFORE A MINUS SIGN IS NEEDED
      DO IPOIN2=1,NPOIN2
         FROL%R(IPOIN2) =  (FROL%R(IPOIN2) - DTROL*GRAVIT*DISSIP_BREAK%R(IPOIN2))/ &
     &    (1.0D0+COEFDT/MAX(CROL(IPOIN2),VERY_SMALL))
!         DISSIP_ROL(IPOIN2) = COEF*FROL%R(IPOIN2)/MAX(CROL(IPOIN2),VERY_SMALL)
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
!>@param[in,out] SYY     yy-component of radiation stress
!>@param[in] NPOIN2    Number of points in the mesh
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!      USE DECLARATIONS_TOMAWAC, ONLY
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

      IF (SURF_ROL) THEN
          IF (DEBUG_SR) THEN
            WRITE (LU,*) 'START RAD_STRESS_SURF_ROL'
          ENDIF


         DO IPOIN2 = 1,NPOIN2
             SXX(IPOIN2) =  SXX(IPOIN2) + FROL%R(IPOIN2)*COS_DIR(IPOIN2)**2
             SXY(IPOIN2) =  SXY(IPOIN2) + FROL%R(IPOIN2)*COS_DIR(IPOIN2)*SIN_DIR(IPOIN2)
             SYY(IPOIN2) =  SYY(IPOIN2) + FROL%R(IPOIN2)*SIN_DIR(IPOIN2)**2
!             TAUX_ROL(IPOIN2) = DISSIP_ROL(IPOIN2)*COS_DIR(IPOIN2)/MAX(CROL(IPOIN2),VERY_SMALL)
!             TAUY_ROL(IPOIN2) = DISSIP_ROL(IPOIN2)*SIN_DIR(IPOIN2)/MAX(CROL(IPOIN2),VERY_SMALL)
         ENDDO



          IF (DEBUG_SR) THEN
            WRITE (LU,*) 'END RAD_STRESS_SURF_ROL'
          ENDIF

      ENDIF


!
!-----------------------------------------------------------------------
!
      RETURN
      END

!***********************************************************************

!                   *****************************
                    SUBROUTINE HS_SURF_ROL (HS,NPOIN2)
!                   *****************************
!

!
!***********************************************************************
! TOMAWAC
!***********************************************************************
!
!>@brief CHANGE IN significant wave height (stokes drift) due to surface rollers
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param[in,out] HS     Significant wave height
!>@param[in] NPOIN2    Number of points in the mesh
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_TOMAWAC, ONLY : GRAVIT
      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPOIN2
      DOUBLE PRECISION, DIMENSION(NPOIN2), INTENT(INOUT) :: HS

!
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: IPOIN2
      DOUBLE PRECISION, PARAMETER :: VERY_SMALL = 1.0D-8
!
!-----------------------------------------------------------------------


      IF (SURF_ROL) THEN
         IF (DEBUG_SR) THEN
            WRITE (LU,*) 'START HS_SURF_ROL'
         ENDIF
         !In his subroutine, and increase in the significant wave height is added to the significant wave height
         !In this way stirring (?) due to Surface rollers and especially stokes drift are 'automatically taken into account in GAIA (see GAIA_CROSS_SHORE)
         DO IPOIN2 = 1,NPOIN2
            HS(IPOIN2) =  SQRT(HS(IPOIN2)**2 + 32.0*FROL%R(IPOIN2)/GRAVIT)
            IF (DEBUG_SR) THEN
              WRITE (LU,*) 'END HS_SURF_ROL'
            ENDIF
         ENDDO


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
      INTEGER :: IERR
!
!-----------------------------------------------------------------------

      IF (SURF_ROL) THEN
          DEALLOCATE(CROL,STAT=IERR)
          CALL CHECK_ALLOCATE(IERR,'END_SURF_ROL:CROL')
          DEALLOCATE(TAUX_ROL,STAT=IERR)
          CALL CHECK_ALLOCATE(IERR,'INIT_SURF_ROL:TAUX_ROL')
          DEALLOCATE(TAUY_ROL,STAT=IERR)
          CALL CHECK_ALLOCATE(IERR,'INIT_SURF_ROL:TAUY_ROL')
          DEALLOCATE(COS_DIR,STAT=IERR)
          CALL CHECK_ALLOCATE(IERR,'INIT_SURF_ROL:COS_DIR')
          DEALLOCATE(SIN_DIR,STAT=IERR)
          CALL CHECK_ALLOCATE(IERR,'INIT_SURF_ROL:SIN_DIR')
          
          !TODO: ADD  OTHER VARIABLES TO BE DEALLOCATED
      ENDIF


!
!-----------------------------------------------------------------------
!
      RETURN
      END

!***********************************************************************

      END MODULE