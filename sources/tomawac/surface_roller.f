! ASUMPPTIONS:
! Wave current interaction is not yet taken into account
! Note that we calculate the "kinematic surface roller energy" (so energy divided by RHO). Unit is m3/s2
      MODULE SURFACE_ROLLER

      USE BIEF
      USE DECLARATIONS_SPECIAL

      IMPLICIT NONE

      !ONLY NEEDED FOR SURFACE ROLLERS, NOT FOR INFRGRAVITY
      TYPE(BIEF_OBJ) :: DISSIP_ROL      
      TYPE(BIEF_OBJ),POINTER :: FROL
      
      TYPE :: DATA_SCT
        TYPE(BIEF_OBJ),POINTER :: FROL
        TYPE(BIEF_OBJ),POINTER :: FROL_OLD
        TYPE(BIEF_OBJ),POINTER :: CROLX
        TYPE(BIEF_OBJ),POINTER :: CROLY
        TYPE(BIEF_OBJ),POINTER :: DIVC        
        DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:) :: CROL
        DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:) :: SIN_DIR
        DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:) :: COS_DIR
        DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:) :: FREQ_ROL
        DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:) :: DIR_ROL
        DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:) :: N
        DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:) :: CFRIC
        DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:) :: KH
        ! FOR PROPAGATION
        TYPE(BIEF_OBJ),POINTER ::      SHPROL
        INTEGER, ALLOCATABLE, DIMENSION(:)   :: ELTROL, ETAROL
        INTEGER, ALLOCATABLE, DIMENSION(:,:) :: ITR_ROL
        INTEGER, ALLOCATABLE, DIMENSION(:)   :: ISUBROL
        DOUBLE PRECISION :: DTROL
        ! TIME
        DOUBLE PRECISION :: AT
        TYPE(BIEF_MESH), POINTER :: MESH
        LOGICAL :: IS_USED = .FALSE.
        LOGICAL :: DEBUG
        INTEGER :: SUBSTEP
      END TYPE

      TYPE (DATA_SCT), ALLOCATABLE, DIMENSION(:) :: SCT

      !EMPTY DATA STRUCTURE
      TYPE(BIEF_OBJ) :: BID
     
      INTEGER, PARAMETER :: MAXSCT = 2
      
      DOUBLE PRECISION, PARAMETER :: VERY_SMALL = 1.0D-8

      PRIVATE

      PUBLIC :: INIT_SURF_ROL,END_SURF_ROL, CALC_SURF_ROL,
     &   RAD_STRESS_SURF_ROL, FROL, POSTPROC_SURF_ROL, DISSIP_ROL,
     &   POINT_SURF_ROL

      SAVE

      CONTAINS


!***********************************************************************
!
!>@brief ALLOCATE MEMORY FOR SURFACE ROLLER MODULE
!
!! @param[in] MESH     The mesh to use
!! @param[in] MODTYPE 'ROL' for surface rollers. 'IGW' for infra gravity waves

      SUBROUTINE POINT_SURF_ROL(MESH,MODTYPE)

!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!

      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_MESH),  INTENT(IN),TARGET :: MESH
      CHARACTER(LEN=3),      INTENT(IN) :: MODTYPE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: IERR,ISCT,IELM2,NPOIN2
!
!-----------------------------------------------------------------------

      IF (.NOT.ALLOCATED(SCT)) THEN
        ALLOCATE(SCT(MAXSCT),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'SURFACE_ROLLER::SCT') 
        !bid only allocated once, hence done here
        CALL BIEF_ALLVEC(1,BID,'BID   ',0,1,1,MESH)
      ENDIF
      
      IELM2 = 11
      NPOIN2 = MESH%NPOIN
      
      CALL GET_MOD_TYPE(MODTYPE,ISCT)
      SCT(ISCT)%IS_USED = .TRUE.


      CALL FIRST_ALL_BIEFOBJ(SCT(ISCT)%FROL)
      CALL BIEF_ALLVEC(1,SCT(ISCT)%FROL ,'FROL  ',IELM2,1,2,MESH)
      !already initialize to zero.
      CALL OS('X=0     ',X=SCT(ISCT)%FROL)
      IF (MODTYPE.EQ.'ROL') THEN
        CALL BIEF_ALLVEC(1,DISSIP_ROL ,'DISROL  ',IELM2,1,2,
     &  MESH)
        FROL=>SCT(ISCT)%FROL
      ENDIF
      
      CALL FIRST_ALL_BIEFOBJ(SCT(ISCT)%FROL_OLD)
      CALL BIEF_ALLVEC(1,SCT(ISCT)%FROL_OLD ,'FROLOL',IELM2 , 1 , 2,
     &  MESH)
      CALL FIRST_ALL_BIEFOBJ(SCT(ISCT)%CROLX)
      CALL BIEF_ALLVEC(1,SCT(ISCT)%CROLX ,'CROLX ',IELM2 , 1 , 2 ,
     & MESH)
      CALL FIRST_ALL_BIEFOBJ(SCT(ISCT)%CROLY)
      CALL BIEF_ALLVEC(1,SCT(ISCT)%CROLY ,'CROLY ',IELM2 , 1 , 2 ,
     &  MESH)
      CALL FIRST_ALL_BIEFOBJ(SCT(ISCT)%SHPROL)
      CALL BIEF_ALLVEC(1,SCT(ISCT)%SHPROL ,'SHPROL',IELM2 , 3 , 2 ,
     &  MESH)
      CALL FIRST_ALL_BIEFOBJ(SCT(ISCT)%DIVC)
      CALL BIEF_ALLVEC(1,SCT(ISCT)%DIVC ,'DIVC  ',IELM2 , 1 , 2 ,
     &  MESH)
      

      !MEMORY FOR CHARACTERISTICS
      ALLOCATE(SCT(ISCT)%ELTROL(NPOIN2),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'INIT_SURF_ROL:ELTROL')
      ALLOCATE(SCT(ISCT)%ETAROL(NPOIN2),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'INIT_SURF_ROL:ETAROL')
      ALLOCATE(SCT(ISCT)%ITR_ROL(NPOIN2,3),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'INIT_SURF_ROL:ITR01')
      ALLOCATE(SCT(ISCT)%ISUBROL(NPOIN2),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'INIT_SURF_ROL:ISUBROL')

      SCT(ISCT)%MESH=>MESH

      ! MEMORY ALLOCATION
      ALLOCATE(SCT(ISCT)%FREQ_ROL(NPOIN2),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'INIT_SURF_ROL:FREQ_ROL')
      ALLOCATE(SCT(ISCT)%DIR_ROL(NPOIN2),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'INIT_SURF_ROL:DIR_ROL')

      ALLOCATE(SCT(ISCT)%CROL(NPOIN2),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'INIT_SURF_ROL:CROL')
      ALLOCATE(SCT(ISCT)%COS_DIR(NPOIN2),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'INIT_SURF_ROL:COS_DIR')
      ALLOCATE(SCT(ISCT)%SIN_DIR(NPOIN2),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'INIT_SURF_ROL:SIN_DIR')
      ALLOCATE(SCT(ISCT)%N(NPOIN2),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'INIT_SURF_ROL:N')
      ALLOCATE(SCT(ISCT)%CFRIC(NPOIN2),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'INIT_SURF_ROL:CFRIC')
      ALLOCATE(SCT(ISCT)%KH(NPOIN2),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'INIT_SURF_ROL:KH')

!
!-----------------------------------------------------------------------
!
      RETURN
      END

!> @brief INTIALIZE SURFACE ROLLER MODULE
!
!! @param[in] DEBUG    Whether debug info is printed
!! @param[in] DT       Time step
!! @param[in] SUBSTEPS Number of substeps per timestep
!! @param[in] MODTYPE 'ROL' for surface rollers. 'IGW' for infra gravity waves

      SUBROUTINE INIT_SURF_ROL(DEBUG,DT,SUBSTEP,MODTYPE)


!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!

      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER,          INTENT(IN) :: DEBUG,SUBSTEP
      DOUBLE PRECISION, INTENT(IN),TARGET :: DT
      CHARACTER(LEN=3),      INTENT(IN) :: MODTYPE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: ISCT
!
!-----------------------------------------------------------------------

      
      CALL GET_MOD_TYPE(MODTYPE,ISCT)

      !COMPATIBILTY CHECKS
 
      SCT(ISCT)%DEBUG = (DEBUG.GT.0)
      IF (SCT(ISCT)%DEBUG) THEN
        WRITE (LU,*) 'START INIT_SURF_ROL'
      ENDIF

      SCT(ISCT)%AT      = 0.D0
      SCT(ISCT)%DTROL   = DT/DBLE(SUBSTEP)
      SCT(ISCT)%SUBSTEP = SUBSTEP

      !INITIAL CONDITIONS
      CALL OS('X=0     ',X=SCT(ISCT)%FROL)
      CALL OS('X=0     ',X=SCT(ISCT)%FROL_OLD)
      IF (MODTYPE.EQ.'ROL') THEN
        CALL OS('X=0     ',DISSIP_ROL)
      ENDIF

      IF (SCT(ISCT)%DEBUG) THEN
        WRITE (LU,*) 'END INIT_SURF_ROL'
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END

!> @brief CALCULATION OF SURFACE ROLLERS
!
!! @param[in] MODTYPE 'ROL' for surface rollers. 'IGW' for infra gravity waves
!! @param[in] TB      Workarrays

      SUBROUTINE CALC_SURF_ROL(MODTYPE,TB,TPEAK,MEANDIR,DEPTH,UNSV2D)

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!

      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=3),   INTENT(IN)    :: MODTYPE
      TYPE(BIEF_OBJ),     INTENT(INOUT) ::TB
      TYPE(BIEF_OBJ),     INTENT(IN), OPTIONAL :: UNSV2D,TPEAK,MEANDIR,
     &                                            DEPTH

!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: I,ISCT
!-----------------------------------------------------------------------

      
      CALL GET_MOD_TYPE(MODTYPE,ISCT)
      IF (SCT(ISCT)%DEBUG) THEN
        WRITE (LU,*) 'START CALC_SURF_ROL'
      ENDIF

      !Do substeps for calculation of surface rollers
      IF (MODTYPE.EQ.'ROL') THEN
        CALL PREPO_SURF_ROL(ISCT)
      ELSE
        IF (PRESENT(TPEAK).AND.PRESENT(MEANDIR).AND. 
     &    PRESENT(DEPTH).AND.PRESENT(UNSV2D)) THEN
          CALL PREPO_INFRAGRAV(ISCT,TPEAK,MEANDIR,DEPTH,UNSV2D)
        ELSE
          WRITE(LU,*) 'INCORRECT FUNCTION CALL TO CALC_SURF_ROL'
          CALL PLANTE(1)
        ENDIF
        CALL BORD_INFRAGRAV(ISCT)
      ENDIF      
      DO I = 1, SCT(ISCT)%SUBSTEP
        SCT(ISCT)%AT=SCT(ISCT)%AT+SCT(ISCT)%DTROL
        CALL PROPA_SURF_ROL(ISCT,TB)
        IF (MODTYPE.EQ.'ROL') THEN
          CALL SOURCE_SURF_ROL(ISCT)
        ELSE
          CALL SOURCE_INFRAGRAV(ISCT,DEPTH,TPEAK)
        ENDIF
        CALL OS('X=Y     ',X=SCT(ISCT)%FROL_OLD,Y=SCT(ISCT)%FROL)
      ENDDO

      IF (SCT(ISCT)%DEBUG) THEN
        WRITE (LU,*) 'END CALC_SURF_ROL'
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
!***********************************************************************


!> @brief PREPARATION OF ADVECTION OF SURFACE ROLLERS
!
!! @param[in] ISCT Number for the module
      SUBROUTINE PREPO_SURF_ROL(ISCT)

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

!
      USE DECLARATIONS_TOMAWAC, ONLY : DEPTH,F,NF,NDIRE,NPOIN2,
     & VARIAN,PROMIN,DEUPI 
      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: ISCT
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: IPOIN2
      DOUBLE PRECISION :: K,TMP
      DOUBLE PRECISION, PARAMETER :: ALPHA_HEDGES = 0.5D0
!
!-----------------------------------------------------------------------

      IF (SCT(ISCT)%DEBUG) THEN
        WRITE (LU,*) 'START PREPO_SURF_ROL'
      ENDIF

      !calculate wave directions and frequency from spectrum
!> @note that no transfer to absoulte frequency is done.
      !So wave-current interaction may not be taken into account correctly

      CALL FREMOY(SCT(ISCT)%FREQ_ROL, F,NF, NDIRE, NPOIN2)
      CALL TETMOY(SCT(ISCT)%DIR_ROL , F, NDIRE,NF,NPOIN2)

      !To substitute H, the dependency of the shallow water wave
      !propagation speed on the wave height (amplitude dispersion) is
      !exploited using an empirical predictor similar to the one proposed
      !by Hedges (1976) for the nonlinear shallow water phase speed
      !assumed that relation works on Hrms.

      CALL TOTNRJ(VARIAN, F, NF, NDIRE, NPOIN2)

      !calculate wave velocities (c=omega/k)
      DO IPOIN2=1,NPOIN2
        TMP = 2.0D0*ALPHA_HEDGES*
     &    SQRT(2.0D0*MAX(VARIAN(IPOIN2),0.0D0))
        CALL WNSCOU(K, SCT(ISCT)%FREQ_ROL(IPOIN2), DEPTH(IPOIN2)+TMP)
        SCT(ISCT)%CROL(IPOIN2) =  DEUPI*SCT(ISCT)%FREQ_ROL(IPOIN2)/K
      ENDDO

      !apply wave directions
      DO IPOIN2=1,NPOIN2
        SCT(ISCT)%COS_DIR(IPOIN2) = COS(SCT(ISCT)%DIR_ROL(IPOIN2))
      ENDDO
      DO IPOIN2=1,NPOIN2
        SCT(ISCT)%SIN_DIR(IPOIN2) = SIN(SCT(ISCT)%DIR_ROL(IPOIN2))
      ENDDO

!> @note that the sin and cos, are chosen such that there is an
      !implicit convertion from the nautical directions in TOMAWAC 
      ! to cartesian ones for the surface rolles
      DO IPOIN2=1,NPOIN2
        SCT(ISCT)%CROLX%R(IPOIN2) = SCT(ISCT)%CROL(IPOIN2)*
     &    SCT(ISCT)%SIN_DIR(IPOIN2)
      ENDDO
      DO IPOIN2=1,NPOIN2
        SCT(ISCT)%CROLY%R(IPOIN2) = SCT(ISCT)%CROL(IPOIN2)*
     &     SCT(ISCT)%COS_DIR(IPOIN2)
      ENDDO

      !wetting drying
      DO IPOIN2=1,NPOIN2
        IF(DEPTH(IPOIN2).LT.PROMIN) THEN
          SCT(ISCT)%CROLX%R(IPOIN2)=0.0D0
          SCT(ISCT)%CROLY%R(IPOIN2)=0.0D0
        ENDIF
      ENDDO

      IF (SCT(ISCT)%DEBUG) THEN
        WRITE (LU,*) 'END PREPO_SURF_ROL'
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END


!> @brief PREPARATION OF ADVECTION OF WAVE MODULATION
!
!! @param[in] ISCT    Number for the module
!! @param[in] TPEAK   Peak wave period
!! @param[in] MEANDIR Mean wave direction
!! @param[in] DEPTH   Water depth
!! @param[in] UNSV2D  Inverse of the base function

      SUBROUTINE PREPO_INFRAGRAV(ISCT,TPEAK,MEANDIR,DEPTH,UNSV2D)
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_TOMAWAC, ONLY : CFROT1,SFROT,GRAVIT,DEUPI,PROMIN,
     & DEGRAD 
      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: ISCT
      TYPE(BIEF_OBJ), INTENT(IN) :: UNSV2D,TPEAK,MEANDIR,
     & DEPTH
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION :: K,FREQ,KH,TMP
      INTEGER IELM,IPOIN2,NPOIN2
!
!-----------------------------------------------------------------------

      IF (SCT(ISCT)%DEBUG) THEN
        WRITE (LU,*) 'START PREPO_INFRAGRAV'
      ENDIF

      
      NPOIN2=TPEAK%DIM1
      !calculate wave velocities (c=omega/k)
      DO IPOIN2=1,NPOIN2
        FREQ =1.D0/TPEAK%R(IPOIN2)!TODO CHECK WHETHER THIS SHOUDL BE TWO PI
        CALL WNSCOU(K, FREQ, DEPTH%R(IPOIN2))
        KH = K*DEPTH%R(IPOIN2)
        TMP = MAX(TANH(KH),VERY_SMALL)
        SCT(ISCT)%N(IPOIN2) = 0.5D0*(1.D0+KH*(1.D0-TMP**2)/TMP)
        SCT(ISCT)%CROL(IPOIN2) = DEUPI*SCT(ISCT)%N(IPOIN2)/
     &   (K*TPEAK%R(IPOIN2))
        SCT(ISCT)%KH(IPOIN2) = KH
        !calculate friction coeffcients
        IF (SFROT.GT.0) THEN
          SCT(ISCT)%CFRIC(IPOIN2) = CFROT1/
     &     (TPEAK%R(IPOIN2)*GRAVIT*(SINH(2.D0*KH))**2)
        ELSE
          SCT(ISCT)%CFRIC(IPOIN2) = 0.D0
        ENDIF
      ENDDO

      !apply wave directions
      DO IPOIN2=1,NPOIN2
        SCT(ISCT)%COS_DIR(IPOIN2) = COS(MEANDIR%R(IPOIN2)*DEGRAD)
      ENDDO
      DO IPOIN2=1,NPOIN2
        SCT(ISCT)%SIN_DIR(IPOIN2) = SIN(MEANDIR%R(IPOIN2)*DEGRAD)
      ENDDO

      !note that the sin and cos, are chosen such that there is an 
      !implicit convertion from the nautical directions in TOMAWAC 
      ! to cartesian ones for the surface rolles
      DO IPOIN2=1,NPOIN2
        SCT(ISCT)%CROLX%R(IPOIN2) = SCT(ISCT)%CROL(IPOIN2)*
     &    SCT(ISCT)%SIN_DIR(IPOIN2)
      ENDDO
      DO IPOIN2=1,NPOIN2
        SCT(ISCT)%CROLY%R(IPOIN2) = SCT(ISCT)%CROL(IPOIN2)*
     &     SCT(ISCT)%COS_DIR(IPOIN2)
      ENDDO

      !wetting drying
      DO IPOIN2=1,NPOIN2
        IF(DEPTH%R(IPOIN2).LT.PROMIN) THEN
          SCT(ISCT)%CROLX%R(IPOIN2)=0.0D0
          SCT(ISCT)%CROLY%R(IPOIN2)=0.0D0
        ENDIF
      ENDDO
      
      !source term for shoaling
      !NO MASKES ELEMENTS (ADD TO LECDON)
      IELM = 11
      CALL VECTOR(SCT(ISCT)%DIVC,'=','GRADF          X',IELM,
     &  -1.D0,SCT(ISCT)%CROLX,BID,BID,BID,BID,BID,SCT(ISCT)%MESH,
     & .FALSE.,BID)
      CALL VECTOR(SCT(ISCT)%DIVC,'+','GRADF          Y',IELM,
     &  -1.D0,SCT(ISCT)%DIVC,BID,BID,BID,BID,BID,SCT(ISCT)%MESH,
     & .FALSE.,BID)
      CALL PARCOM(SCT(ISCT)%DIVC,2,SCT(ISCT)%MESH)
      CALL OS('X=XY    ',X=SCT(ISCT)%DIVC,Y=UNSV2D)
        

      IF (SCT(ISCT)%DEBUG) THEN
        WRITE (LU,*) 'END PREPO_INFRAGRAV'
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END

!>@brief PREPARATION OF THE BOUNDARY CONDITIONS
!
!! @param[in] ISCT Number for the module
      SUBROUTINE BORD_INFRAGRAV(ISCT)
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!

      USE DECLARATIONS_TOMAWAC, ONLY : GRAVIT
      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: ISCT
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: IPTFR,IPOIN
      double precision hs
!
!-----------------------------------------------------------------------

      IF (SCT(ISCT)%DEBUG) THEN
        WRITE (LU,*) 'START BORD_INFRAGRAV'
      ENDIF

      !TODO:
      !this is a temporary code
      do iptfr=1,sct(isct)%mesh%nptfr
        ipoin = sct(isct)%mesh%nbor%i(iptfr)
        hs = 1.D0+0.3d0*sin(0.1047*sct(isct)%AT)
        sct(isct)%FROL_OLD%R(ipoin) = GRAVIT/16.D0*HS**2
        !sct(isct)%FROL_OLD%R(ipoin) = 1.D0
      enddo
      
      IF (SCT(ISCT)%DEBUG) THEN
        WRITE (LU,*) 'END BORD_INFRAGRAV'
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END

!> @brief ADVECTION OF SURFACE ROLLERS USING CHARACTERISTIC METHOD
!
!! @param[in]     ISCT    Number for the module
!! @param[in,out] TB      Workarrays

      SUBROUTINE PROPA_SURF_ROL(ISCT,TB)
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!

      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) ::ISCT
      TYPE(BIEF_OBJ), INTENT(INOUT) ::TB
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      !EMPTY DATA TYPES
      TYPE(SLVCFG) :: SLVBID
      INTEGER      :: NPOIN2,NELEM2,IELM2
!
!-----------------------------------------------------------------------

      IF (SCT(ISCT)%DEBUG) THEN
        WRITE (LU,*) 'START PROPA_SURF_ROL'
      ENDIF
      IELM2  = 11
      NPOIN2 = SCT(ISCT)%MESH%NPOIN
      NELEM2 = SCT(ISCT)%MESH%NELEM

      CALL CHARAC(
     &            SCT(ISCT)%FROL_OLD,SCT(ISCT)%FROL,1,
                  !advection velocity
     &            SCT(ISCT)%CROLX,SCT(ISCT)%CROLY,
                  !not used
     &            BID,BID,BID,BID,
     &            SCT(ISCT)%DTROL,SCT(ISCT)%MESH%IFABOR,IELM2,
     &            NPOIN2,1,1,1,.FALSE.,SCT(ISCT)%SHPROL,
                  ! not used
     &            BID,BID,TB,
     &            SCT(ISCT)%ELTROL,
                  !not used
     &            SCT(ISCT)%ETAROL,SCT(ISCT)%ETAROL,
                  !integer work array
     &            SCT(ISCT)%ITR_ROL(1:NPOIN2,1),
                  !arrival sub-domain(was already 2d)
     &            SCT(ISCT)%ISUBROL,
     &            SCT(ISCT)%ITR_ROL(1:NPOIN2,2),SCT(ISCT)%MESH,
     &            NELEM2,NELEM2,
     &            SCT(ISCT)%MESH%IKLE,
     &            SCT(ISCT)%MESH%SURDET,
                  !for weak char; not used
     &            BID,BID,SLVBID,0.D0,.FALSE.,3,BID,1,
!                 a posteriori interpolation
     &            .FALSE.,
!                 and periodicity
     &            .FALSE.)

      IF (SCT(ISCT)%DEBUG) THEN
        WRITE (LU,*) 'END PROPA_SURF_ROL'
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END

!> @brief SOURCE AND SINK TERMS FOR SURFACE ROLLERS
!
!! @param[in] ISCT    Number for the module
      SUBROUTINE SOURCE_SURF_ROL(ISCT)
                    
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_TOMAWAC, ONLY : BETA_S_SURFROL,BETA_2_SURFROL,
     &  DISSIP_BREAK,GRAVIT
      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) ::ISCT
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: IPOIN2
      DOUBLE PRECISION :: COEF, COEFDT, DTROL
!
!-----------------------------------------------------------------------
      IF (SCT(ISCT)%DEBUG) THEN
        WRITE (LU,*) 'START SOURCE_SURF_ROL'
      ENDIF

      DTROL = SCT(ISCT)%DTROL
      COEF = 2.0D0*GRAVIT*BETA_S_SURFROL/BETA_2_SURFROL
      COEFDT = COEF*DTROL

      !update surface roller energy
      !SCHEME: E(N+1)-E(N) = DT*(SOURCE(N)-SINK(N+1))
      !explicit source
      !implicit sink

      ! Note that dissip_break is negative.
      ! Therefore a minus sign is needed.
      ! Also note that (due to roundoff error?), the maxz is needed
      !  to prevent very small negative values (1e-19)
      DO IPOIN2=1,SCT(ISCT)%MESH%NPOIN
        SCT(ISCT)%FROL%R(IPOIN2) =  MAX((SCT(ISCT)%FROL%R(IPOIN2) - 
     &    DTROL*GRAVIT*DISSIP_BREAK%R(IPOIN2))/
     &    (1.0D0+COEFDT/MAX(SCT(ISCT)%CROL(IPOIN2),VERY_SMALL)),0.0D0)
        DISSIP_ROL%R(IPOIN2) = COEF*SCT(ISCT)%FROL%R(IPOIN2)/
     &     MAX(SCT(ISCT)%CROL(IPOIN2),VERY_SMALL)
      ENDDO


      IF (SCT(ISCT)%DEBUG) THEN
        WRITE (LU,*) 'END SOURCE_SURF_ROL'
      ENDIF

!
!-----------------------------------------------------------------------
!
      RETURN
      END

!> @brief SOURCE AND SINK TERMS FOR WAVE MODULATION
!
!! @param[in] ISCT    Number for the module
!! @param[in] DEPTH   Water depth
!! @param[in] TPEAK   Peak wave period
!
      SUBROUTINE SOURCE_INFRAGRAV(ISCT,DEPTH,TPEAK)
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_TOMAWAC, ONLY: GAM2RO,IEXPRO,ALFARO
      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) ::ISCT
      TYPE(BIEF_OBJ), INTENT(IN) :: DEPTH,TPEAK
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION DTROL, HMAX,HRMS, QB, DBREAK, DISIMP,
     & DSHOALIMP,DSHOALEXP
      INTEGER IPOIN2,NPOIN2
!
!-----------------------------------------------------------------------
      IF (SCT(ISCT)%DEBUG) THEN
        WRITE (LU,*) 'START SOURCE_INFRAGRAV'
      ENDIF

      !TODO
      NPOIN2 = DEPTH%DIM1
      DTROL = SCT(ISCT)%DTROL
      
      DO IPOIN2=1,NPOIN2
        !DEPTH INDUCDED BREAKING (ROELVINK)
        
        HRMS = 2.D0*SQRT(2.D0*SCT(ISCT)%FROL%R(IPOIN2))
        HMAX = GAM2RO*DEPTH%R(IPOIN2)
        QB = 1.D0-EXP(-(HRMS/HMAX)**IEXPRO)
        !COEFFICIENT FOR BREAKING (IMPLICIT)
        DBREAK = 2.D0*ALFARO*QB/TPEAK%R(IPOIN2)
        
        !FRICTION
        ! CHOSEN CONSISNTENT WITH THE FORMULATION IN TOMAWAC
        !SO IT IS LINEARIZED.
        ! NOT SURE IF THAT IS THE BEST CHOICE

        !SHOALING
        DSHOALEXP = MAX(SCT(ISCT)%DIVC%R(IPOIN2),0.D0)
        DSHOALIMP = -MIN(SCT(ISCT)%DIVC%R(IPOIN2),0.D0)
!        DSHOALEXP = 0.d0
!        DSHOALIMP = 0.d0
        
        DISIMP = DSHOALIMP+DBREAK+SCT(ISCT)%CFRIC(IPOIN2)
        !COMPUTATION OF INFLUENCES OF THE SOURCES
        SCT(ISCT)%FROL%R(IPOIN2) =  MAX((SCT(ISCT)%FROL%R(IPOIN2) - 
     &    DTROL*DSHOALEXP)/
     &    (1.0D0+DTROL*DISIMP),0.0D0)
      ENDDO
      
      
      IF (SCT(ISCT)%DEBUG) THEN
        WRITE (LU,*) 'END SOURCE_INFRAGRAV'
      ENDIF

!
!-----------------------------------------------------------------------
!
      RETURN
      END

!> @brief RADIATION STRESS DUE TO SURFACE ROLLERS
!!
!! @param[in,out] SXX     xx-component of radiation stress
!! @param[in,out] SXY     xy-component of radiation stress
!! @param[in,out] SYY     yy-component of radiation stress
!! @param[in]     NPOIN2  Number of points in the mesh
!! @param[in]     MODTYPE 'ROL' for surface rollers. 'IGW' for infra gravity waves

      SUBROUTINE RAD_STRESS_SURF_ROL
     &                  (SXX,SXY,SYY,NPOIN2,MODTYPE)
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPOIN2
      DOUBLE PRECISION, DIMENSION(NPOIN2), INTENT(INOUT) :: SXX,SXY,SYY
      CHARACTER(LEN=3),      INTENT(IN) :: MODTYPE      
!
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: IPOIN2,ISCT
!
!-----------------------------------------------------------------------

      CALL GET_MOD_TYPE(MODTYPE,ISCT)
      
      IF (SCT(ISCT)%DEBUG) THEN
        WRITE (LU,*) 'START RAD_STRESS_SURF_ROL'
      ENDIF
      
      IF (MODTYPE.EQ.'ROL') THEN
        !simplified theory, because only in the breaker zone
        DO IPOIN2 = 1,SCT(ISCT)%MESH%NPOIN
          SXX(IPOIN2) =  SXX(IPOIN2) + SCT(ISCT)%FROL%R(IPOIN2)*
     &     SCT(ISCT)%COS_DIR(IPOIN2)**2
          SXY(IPOIN2) =  SXY(IPOIN2) + SCT(ISCT)%FROL%R(IPOIN2)*
     &      SCT(ISCT)%COS_DIR(IPOIN2)*SCT(ISCT)%SIN_DIR(IPOIN2)
          SYY(IPOIN2) =  SYY(IPOIN2) + SCT(ISCT)%FROL%R(IPOIN2)*
     &     SCT(ISCT)%SIN_DIR(IPOIN2)**2
        ENDDO
      ELSE
        !wave modulation for infragravity waves.
        !in full domain, so complete theory        
        DO IPOIN2 = 1,SCT(ISCT)%MESH%NPOIN
          SXX(IPOIN2) =  SCT(ISCT)%FROL%R(IPOIN2)*
     &     ((1.D0+SCT(ISCT)%COS_DIR(IPOIN2)**2)*
     &        SCT(ISCT)%N(IPOIN2)-0.5D0)
          SXY(IPOIN2) =  SCT(ISCT)%FROL%R(IPOIN2)*SCT(ISCT)%N(IPOIN2)*
     &      SCT(ISCT)%COS_DIR(IPOIN2)*SCT(ISCT)%SIN_DIR(IPOIN2)
          SYY(IPOIN2) =  SCT(ISCT)%FROL%R(IPOIN2)*
     &     ((1.D0+SCT(ISCT)%SIN_DIR(IPOIN2)**2)*
     &        SCT(ISCT)%N(IPOIN2)-0.5D0)
        ENDDO
      ENDIF
      !sxx = 0.d0
      !sxy = 0.d0
      !syy = 0.d0

      IF (SCT(ISCT)%DEBUG) THEN
        WRITE (LU,*) 'END RAD_STRESS_SURF_ROL'
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END

!> @brief POSTPROCESSING SURFACE ROLLERS
!
!! @param[in] MODTYPE 'ROL' for surface rollers. 'IGW' for infra gravity waves

      SUBROUTINE POSTPROC_SURF_ROL(MODTYPE,TP,HS,UBOT)
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_TOMAWAC, ONLY : CPL_WAC_DATA,PI,GRAVIT
      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=3),      INTENT(IN) :: MODTYPE
      TYPE(BIEF_OBJ), INTENT(IN),OPTIONAL :: TP
      TYPE(BIEF_OBJ), INTENT(INOUT),OPTIONAL :: HS,UBOT
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: IPOIN2,ISCT
!
!-----------------------------------------------------------------------

      CALL GET_MOD_TYPE(MODTYPE,ISCT)
      IF (SCT(ISCT)%DEBUG) THEN
        WRITE (LU,*) 'START POSTPROC_SURF_ROL'
      ENDIF

      IF (MODTYPE.EQ.'ROL')THEN
        DO IPOIN2 = 1,SCT(ISCT)%MESH%NPOIN
          CPL_WAC_DATA%SURFROL_TEL%R(IPOIN2)=SCT(ISCT)%FROL%R(IPOIN2)
        ENDDO
        DO IPOIN2 = 1,SCT(ISCT)%MESH%NPOIN
          CPL_WAC_DATA%SURFDIS_TEL%R(IPOIN2)=DISSIP_ROL%R(IPOIN2)
        ENDDO
      ELSE
         !update wave heigh
         IF (.NOT.PRESENT(UBOT).OR..NOT.PRESENT(HS)) THEN
           WRITE(LU,*) 'ERROR IN CALL TO POSTPROC_SURF_ROL'
           CALL PLANTE(1)
         ENDIF
         DO IPOIN2 = 1,SCT(ISCT)%MESH%NPOIN
           HS%R(IPOIN2) = 4.D0*SQRT(SCT(ISCT)%FROL%R(IPOIN2)/GRAVIT)
         ENDDO
         !monochromatic near bed velocity
         !todo double check if diviosn by sqrt(2) is needed!!!
         DO IPOIN2 = 1,SCT(ISCT)%MESH%NPOIN
           UBOT%R(IPOIN2) = PI*HS%R(IPOIN2)*SQRT(2.D0)/(TP%R(IPOIN2)* 
     &        SINH(SCT(ISCT)%KH(IPOIN2)))
         ENDDO
        
      ENDIF


      IF (SCT(ISCT)%DEBUG) THEN
        WRITE (LU,*) 'END POSTPROC_SURF_ROL'
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END

!> @brief DEALLOCATE VARIABLES FOR SURFACE ROLLERS
!
!! @param[in] MODTYPE 'ROL' for surface rollers. 'IGW' for infra gravity waves

      SUBROUTINE END_SURF_ROL(MODTYPE)
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
      CHARACTER(LEN=3),      INTENT(IN) :: MODTYPE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: IERR,ISCT,I
      LOGICAL :: STILL_USED
!
!-----------------------------------------------------------------------

      CALL GET_MOD_TYPE(MODTYPE,ISCT)
      IF (MODTYPE.EQ.'ROL')THEN
        CALL  BIEF_DEALLVEC(DISSIP_ROL)
      ENDIF
      
      IF (SCT(ISCT)%IS_USED) THEN
        SCT(ISCT)%IS_USED = .FALSE.

        
        CALL  BIEF_DEALLVEC(SCT(ISCT)%FROL)
        CALL  BIEF_DEALLVEC(SCT(ISCT)%FROL_OLD)
        CALL  BIEF_DEALLVEC(SCT(ISCT)%CROLX)
        CALL  BIEF_DEALLVEC(SCT(ISCT)%CROLY)
        CALL  BIEF_DEALLVEC(SCT(ISCT)%DIVC)
        CALL  BIEF_DEALLVEC(SCT(ISCT)%SHPROL)
        

        DEALLOCATE(SCT(ISCT)%ELTROL, STAT=IERR)
        CALL CHECK_CALL(IERR,'DEALLOCATE ELTROL')
        DEALLOCATE(SCT(ISCT)%ETAROL, STAT=IERR)
        CALL CHECK_CALL(IERR,'DEALLOCATE ETAROL')
        DEALLOCATE(SCT(ISCT)%ITR_ROL, STAT=IERR)
        CALL CHECK_CALL(IERR,'DEALLOCATE ITR_ROL')
        DEALLOCATE(SCT(ISCT)%ISUBROL, STAT=IERR)
        CALL CHECK_CALL(IERR,'DEALLOCATE ISUBROL')

        DEALLOCATE(SCT(ISCT)%FREQ_ROL, STAT=IERR)
        CALL CHECK_CALL(IERR,'DEALLOCATE FREQ_ROL')
        DEALLOCATE(SCT(ISCT)%DIR_ROL, STAT=IERR)
        CALL CHECK_CALL(IERR,'DEALLOCATE DIR_ROL')
        DEALLOCATE(SCT(ISCT)%CROL, STAT=IERR)
        CALL CHECK_CALL(IERR,'DEALLOCATE CROL')
        DEALLOCATE(SCT(ISCT)%COS_DIR, STAT=IERR)
        CALL CHECK_CALL(IERR,'DEALLOCATE COS_DIR')
        DEALLOCATE(SCT(ISCT)%SIN_DIR, STAT=IERR)
        CALL CHECK_CALL(IERR,'DEALLOCATE SIN_DIR')
        DEALLOCATE(SCT(ISCT)%N, STAT=IERR)
        CALL CHECK_CALL(IERR,'DEALLOCATE N')
        DEALLOCATE(SCT(ISCT)%CFRIC, STAT=IERR)
        CALL CHECK_CALL(IERR,'DEALLOCATE CFRIC')
        DEALLOCATE(SCT(ISCT)%KH, STAT=IERR)
        CALL CHECK_CALL(IERR,'DEALLOCATE KH')
        
      ENDIF
      
      STILL_USED = .FALSE.
      DO I = 1,MAXSCT
        IF (SCT(I)%IS_USED) THEN
          STILL_USED = .TRUE.
        ENDIF
      ENDDO
      
      IF (.NOT.STILL_USED) THEN
        DEALLOCATE(SCT, STAT=IERR)
        CALL CHECK_CALL(IERR,'DEALLOCATE SCT')
        CALL  BIEF_DEALLVEC(BID)
      ENDIF  
        
      
!
!-----------------------------------------------------------------------
!
      RETURN
      END

!> @brief INTIALIZE SURFACE ROLLER MODULE
!
!! @param[in,out] isct     Module number
!! @param[in]     modtype 'ROL' for surface rollers. 'IGW' for infra gravity waves

      SUBROUTINE GET_MOD_TYPE(MODTYPE,ISCT)
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!

      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER,          INTENT(INOUT) :: ISCT
      CHARACTER(LEN=3), INTENT(IN)    :: MODTYPE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!-----------------------------------------------------------------------
      
      IF (MODTYPE.EQ.'ROL') THEN
        ISCT = 1
      ELSEIF (MODTYPE.EQ.'IGW') THEN
        ISCT = 2
      ELSE
        WRITE (LU,*) 'SURFACE_ROLLER :: UNKNOWN MODEL TYPE'
        CALL PLANTE(1)
      ENDIF

      RETURN
      END

      END MODULE
