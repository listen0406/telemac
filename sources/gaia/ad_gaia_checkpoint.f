
!     ********************************************
      MODULE AD_GAIA_CHECKPOINT
!     ********************************************
!
      USE BIEF_DEF
!      USE FRICTION_DEF
!
      IMPLICIT NONE

      PRIVATE

      PUBLIC :: CHECKPOINT_GAI_INIT
      PUBLIC :: CHECKPOINT_GAI_STORE, CHECKPOINT_GAI_RESTORE
      PUBLIC :: CHECKPOINT_GAI_COPY_TO_TMP_CP
      PUBLIC :: CHECKPOINT_GAI_COPY_FROM_TMP_CP
!!      PUBLIC :: CHECKPOINT_GAI_COMPARE

      PUBLIC :: GAI_ADJ_BUFFER,         GAI_TMP_CP

      TYPE CHECKPOINT_GAI_TYPE
!        SEDIMENT FRACTION FOR EACH CHECKPOINT,LAYER, CLASS, POINT
        DOUBLE PRECISION,DIMENSION(:,:,:), ALLOCATABLE       :: AVAIL
!     LAYER THICKNESSES AS DOUBLE PRECISION
        DOUBLE PRECISION,DIMENSION(:,:),   ALLOCATABLE       :: ES
!     SEDIMENT COMPOSITION
!!        TYPE(BIEF_OBJ)                                       :: AVAI
!        Active Layer Thickness
!!        TYPE(BIEF_OBJ)                                       :: ELAY
!        EVOLUTION
        TYPE(BIEF_OBJ)                                       :: E
!        Active Stratum Thickness
!!        TYPE(BIEF_OBJ)                                       :: ESTRAT
!        MEAN DIAMETER OF ACTIVE-LAYER
        TYPE(BIEF_OBJ)                                       :: ACLADM
!        BOTTOM FRICTION COEFFICIENT (CHEZY, NIKURADSE OR STICKLER)
        TYPE(BIEF_OBJ)                                       :: CHESTR
!        BOTTOM ELEVATION
        TYPE(BIEF_OBJ)                                       :: ZF
!        NON ERODABLE (RIGID) BOTTOM ELEVATION
        TYPE(BIEF_OBJ)                                       :: ZR
!        MAXIMUM EVOLUTION
        TYPE(BIEF_OBJ)                                       :: EMAX
!!
!$$$!       Simulation time
!$$$      DOUBLE PRECISION                                      :: AT

      END TYPE CHECKPOINT_GAI_TYPE

      TYPE(CHECKPOINT_GAI_TYPE), DIMENSION(:),
     &                    ALLOCATABLE, TARGET        :: CP_GAI


      TYPE(CHECKPOINT_GAI_TYPE), POINTER             :: GAI_ADJ_BUFFER
      TYPE(CHECKPOINT_GAI_TYPE), POINTER             :: GAI_TMP_CP

      ! Number of Check Points
      INTEGER                                         :: NUMCP_GAI = -1

!

      CONTAINS


!     ******************************
      SUBROUTINE CHECKPOINT_GAI_INIT
!     ******************************
     &( NUMCP )
!
!***********************************************************************
! GAIA
!***********************************************************************
!
!
!>@brief  Allocates / Inits all Checkpointing Parameters / Struktures
!!        Use this only ones outside of the time loop
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param[in] NUMCP Number of checkpoints to allocate
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_GAIA

      INTEGER, INTENT(IN)  :: NUMCP

      INTEGER K

      PRINT *,'CHECKPOINT_GAI_INIT : NUMCP ', NUMCP

      IF ( NUMCP_GAI .NE. -1 )  THEN
        WRITE(LU,*)
     &       'CHECKPOINT_GAI_INIT :: CHECKPOINTS ALREADY INITIALISED'
        CALL PLANTE(1)
        STOP
      ENDIF

!-----------------------------------------------------------------------

      NUMCP_GAI = NUMCP

      ALLOCATE( CP_GAI(-2:NUMCP_GAI) )

      DO K = -2, NUMCP_GAI
!
!     COMPONENTS OF VELOCITY

        ALLOCATE(CP_GAI(K)%AVAIL(NPOIN,9,NSICLA)) ! FRACTION OF EACH CLASS FOR EACH LAYER
        ALLOCATE(CP_GAI(K)%ES(NPOIN,9))           ! THICKNESS OF EACH CLASS ???

!       SEDIMENT COMPOSITION
!         CALL ALLBLO(CP_GAI(K)%AVAI  , 'AVAI  ')       ! FRACTION OF EACH CLASS FOR THE TWO FIRST LAYERS
!       Active Layer Thickness
!         CALL BIEF_ALLVEC(1,CP_GAI(K)%ELAY, 'ELAY  ', IELMT, 1, 2,MESH) ! ACTIVE LAYER THICKNESS
!       EVOLUTION
        CALL BIEF_ALLVEC(1,CP_GAI(K)%E     ,'E     ', IELMT, 1, 2,MESH)
!       Active Stratum Thickness
!         CALL BIEF_ALLVEC(1,CP_GAI(K)%ESTRAT, 'ESTRAT', IELMT,1,2,MESH) ! 2ND LAYER THICKNESS
!       MEAN DIAMETER OF ACTIVE-LAYER
        CALL BIEF_ALLVEC(1,CP_GAI(K)%ACLADM,'ACLADM', IELMT,1,2,MESH) ! MEAN DIAMETER IN ACTIVE LAYER
!       BOTTOM FRICTION COEFFICIENT (CHEZY, NIKURADSE OR STICKLER)
        CALL BIEF_ALLVEC(1,CP_GAI(K)%CHESTR,'CHESTR', IELMT,1,2,MESH) ! FRICTION COEFFICIENT
!       BOTTOM ELEVATION
        CALL BIEF_ALLVEC(1,CP_GAI(K)%ZF    ,'ZF    ', IELMT,1,2,MESH) ! BED ELEVATIONS
!       NON ERODABLE (RIGID) BOTTOM ELEVATION
        CALL BIEF_ALLVEC(1,CP_GAI(K)%ZR    ,'ZR    ', IELMT,1,2,MESH) ! NON-ERODABLE BED ELEVATIONS
!       MAXIMUM EVOLUTION
        CALL BIEF_ALLVEC(1,CP_GAI(K)%EMAX  ,'EMAX  ', IELMT,1,2,MESH) ! VARIABLES E SUMMED U
!
      ENDDO

!     Set pointer for adjoint buffer
      GAI_ADJ_BUFFER => CP_GAI(-1)
      GAI_TMP_CP     => CP_GAI(-2)

      RETURN
      END SUBROUTINE CHECKPOINT_GAI_INIT


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

!     *******************************
      SUBROUTINE CHECKPOINT_GAI_STORE
!     *******************************
     &(CP_ID)
!
!***********************************************************************
! GAIA
!***********************************************************************
!
!
!>@brief Stores a CHECKPOINT of the main GAIA PARAMETERS
!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param[in] CP_ID Checkpoint slot to overwrite.
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_GAIA

      INTEGER,          INTENT(IN) :: CP_ID

      INTEGER I,J,K, N

      PRINT *,'CHECKPOINT_GAI_STORE: LT, CP_ID ',LT, CP_ID

      IF ( NUMCP_GAI .EQ. -1 )  THEN
        WRITE(LU,*)  'CHECKPOINT_GAI_STORE ::',
     &       ' CHECKPOINT SYSTEM NOT INTIALISED'
        CALL PLANTE(1)
        STOP
      ENDIF

      IF ( CP_ID < 0 .OR. CP_ID .GT. NUMCP_GAI )  THEN
        WRITE(LU,*)
     &       'CHECKPOINT_GAI_STORE :: WRONG CHECKPOINT ID ', CP_ID
        CALL PLANTE(1)
        STOP
      ENDIF

      CP_GAI(CP_ID)%AVAIL   = AVAIL   ! FRACTION OF EACH CLASS FOR EACH LAYER
      CP_GAI(CP_ID)%ES      = ES(I,J) ! THICKNESS OF EACH CLASS ???

!        SEDIMENT COMPOSITION
      !  CALL OS('X=Y     ',X=CP_GAI(CP_ID)%AVAI    ,Y=AVAI) ! FRACTION OF EACH CLASS FOR THE TWO FIRST LAYERS
!        Active Layer Thickness
      !  CALL OS('X=Y     ',X=CP_GAI(CP_ID)%ELAY    ,Y=ELAY) ! ACTIVE LAYER THICKNESS
!        EVOLUTION
      CALL OS('X=Y     ',X=CP_GAI(CP_ID)%E       ,Y=E)
!        Active Stratum Thickness
      !  CALL OS('X=Y     ',X=CP_GAI(CP_ID)%ESTRAT  ,Y=ESTRAT) ! 2ND LAYER THICKNESS
!        MEAN DIAMETER OF ACTIVE-LAYER
      CALL OS('X=Y     ',X=CP_GAI(CP_ID)%ACLADM  ,Y=ACLADM) ! MEAN DIAMETER IN ACTIVE LAYER
!        BOTTOM FRICTION COEFFICIENT (CHEZY, NIKURADSE OR STICKLER)
      CALL OS('X=Y     ',X=CP_GAI(CP_ID)%CHESTR  ,Y=CHESTR) ! FRICTION COEFFICIENT
!        BOTTOM ELEVATION
      CALL OS('X=Y     ',X=CP_GAI(CP_ID)%ZF      ,Y=ZF) ! BED ELEVATIONS
!        NON ERODABLE (RIGID) BOTTOM ELEVATION
      CALL OS('X=Y     ',X=CP_GAI(CP_ID)%ZR      ,Y=ZR) ! NON-ERODABLE BED ELEVATIONS
!        MAXIMUM EVOLUTION
      CALL OS('X=Y     ',X=CP_GAI(CP_ID)%EMAX    ,Y=EMAX) ! VARIABLES E SUMMED U

!-----------------------------------------------------------------------

!$$$!     Simulation time
!$$$      CP_GAI(CP_ID)%AT  = AT

      RETURN
      END SUBROUTINE CHECKPOINT_GAI_STORE


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

!                       *********************************
                        SUBROUTINE CHECKPOINT_GAI_RESTORE
!                       *********************************
     &(CP_ID)
!
!***********************************************************************
! GAIA
!***********************************************************************
!
!
!
!>@brief Restores a CHECKPOINT of the main GAIA PARAMETERS
!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param[in] CP_ID Checkpoint slot to read
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!
!***********************************************************************
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_GAIA

      INTEGER,          INTENT(IN) :: CP_ID

      INTEGER                      :: I, J, K

      PRINT *,'CHECKPOINT_GAI_RESTORE : LT, CP_ID ',LT, CP_ID

      IF ( NUMCP_GAI .EQ. -1 )  THEN
        WRITE(LU,*)  'CHECKPOINT_GAI_RESTORE ::',
     &       ' CHECKPOINT SYSTEM NOT INTIALISED'
        CALL PLANTE(1)
        STOP
      ENDIF

      IF ( CP_ID < 0 .OR. CP_ID .GT. NUMCP_GAI )  THEN
        WRITE(LU,*)
     &       'CHECKPOINT_GAI_RESTORE :: WRONG CHECKPOINT ID ', CP_ID
        CALL PLANTE(1)
        STOP
      ENDIF

      AVAIL  = CP_GAI(CP_ID)%AVAIL   ! FRACTION OF EACH CLASS FOR EACH LAYER
      ES     = CP_GAI(CP_ID)%ES      ! THICKNESS OF EACH CLASS ???

!        SEDIMENT COMPOSITION
      !CALL OS('X=Y     ',Y=CP_GAI(CP_ID)%AVAI    ,X=AVAI) ! FRACTION OF EACH CLASS FOR THE TWO FIRST LAYERS
!        Active Layer Thickness
      !CALL OS('X=Y     ',Y=CP_GAI(CP_ID)%ELAY    ,X=ELAY) ! ACTIVE LAYER THICKNESS
!        EVOLUTION
      CALL OS('X=Y     ',Y=CP_GAI(CP_ID)%E       ,X=E)
!        Active Stratum Thickness
      !CALL OS('X=Y     ',Y=CP_GAI(CP_ID)%ESTRAT  ,X=ESTRAT) ! 2ND LAYER THICKNESS
!        MEAN DIAMETER OF ACTIVE-LAYER
      CALL OS('X=Y     ',Y=CP_GAI(CP_ID)%ACLADM  ,X=ACLADM) ! MEAN DIAMETER IN ACTIVE LAYER
!        BOTTOM FRICTION COEFFICIENT (CHEZY, NIKURADSE OR STICKLER)
      CALL OS('X=Y     ',Y=CP_GAI(CP_ID)%CHESTR  ,X=CHESTR) ! FRICTION COEFFICIENT
!        BOTTOM ELEVATION
      CALL OS('X=Y     ',Y=CP_GAI(CP_ID)%ZF      ,X=ZF) ! BED ELEVATIONS
!        NON ERODABLE (RIGID) BOTTOM ELEVATION
      CALL OS('X=Y     ',Y=CP_GAI(CP_ID)%ZR      ,X=ZR) ! NON-ERODABLE BED ELEVATIONS
!        MAXIMUM EVOLUTION
      CALL OS('X=Y     ',Y=CP_GAI(CP_ID)%EMAX    ,X=EMAX) ! VARIABLES E SUMMED U

!-----------------------------------------------------------------------

!$$$!     Simulation time
!$$$      AT = CP_GAI(CP_ID)%AT

      RETURN
      END SUBROUTINE CHECKPOINT_GAI_RESTORE


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

!     ****************************************
      SUBROUTINE CHECKPOINT_GAI_COPY_TO_TMP_CP
!     ****************************************
     &()
!
!***********************************************************************
! GAIA
!***********************************************************************
!
!
!>@brief Stores a CHECKPOINT of the main GAIA PARAMETERS
!
!

      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_GAIA

      INTEGER I,J,K, N

      PRINT *,'CHECKPOINT_GAI_COPY_TO_TMP_CP: LT ',LT

      IF ( NUMCP_GAI .EQ. -1 )  THEN
        WRITE(LU,*)  'CHECKPOINT_GAI_COPY_TO_TMP_CP ::',
     &       ' CHECKPOINT SYSTEM NOT INTIALISED'
        CALL PLANTE(1)
        STOP
      ENDIF


      CP_GAI(-2)%AVAIL   = AVAIL   ! FRACTION OF EACH CLASS FOR EACH LAYER
      CP_GAI(-2)%ES      = ES(I,J) ! THICKNESS OF EACH CLASS ???

!        SEDIMENT COMPOSITION
      !  CALL OS('X=Y     ',X=CP_GAI(-2)%AVAI    ,Y=AVAI) ! FRACTION OF EACH CLASS FOR THE TWO FIRST LAYERS
!        Active Layer Thickness
      !  CALL OS('X=Y     ',X=CP_GAI(-2)%ELAY    ,Y=ELAY) ! ACTIVE LAYER THICKNESS
!        EVOLUTION
      CALL OS('X=Y     ',X=CP_GAI(-2)%E       ,Y=E)
!        Active Stratum Thickness
      !  CALL OS('X=Y     ',X=CP_GAI(-2)%ESTRAT  ,Y=ESTRAT) ! 2ND LAYER THICKNESS
!        MEAN DIAMETER OF ACTIVE-LAYER
      CALL OS('X=Y     ',X=CP_GAI(-2)%ACLADM  ,Y=ACLADM) ! MEAN DIAMETER IN ACTIVE LAYER
!        BOTTOM FRICTION COEFFICIENT (CHEZY, NIKURADSE OR STICKLER)
      CALL OS('X=Y     ',X=CP_GAI(-2)%CHESTR  ,Y=CHESTR) ! FRICTION COEFFICIENT
!        BOTTOM ELEVATION
      CALL OS('X=Y     ',X=CP_GAI(-2)%ZF      ,Y=ZF) ! BED ELEVATIONS
!        NON ERODABLE (RIGID) BOTTOM ELEVATION
      CALL OS('X=Y     ',X=CP_GAI(-2)%ZR      ,Y=ZR) ! NON-ERODABLE BED ELEVATIONS
!        MAXIMUM EVOLUTION
      CALL OS('X=Y     ',X=CP_GAI(-2)%EMAX    ,Y=EMAX) ! VARIABLES E SUMMED U

!-----------------------------------------------------------------------

!$$$!     Simulation time
!$$$      CP_GAI(-2)%AT  = AT

      RETURN
      END SUBROUTINE CHECKPOINT_GAI_COPY_TO_TMP_CP


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

!                       *****************
                        SUBROUTINE CHECKPOINT_GAI_COPY_FROM_TMP_CP
!                       *****************
     &()
!
!***********************************************************************
! GAIA
!***********************************************************************
!
!
!
!>@brief RESTORES a CHECKPOINT of the main GAIA PARAMETERS
!
!
!
!***********************************************************************
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_GAIA

      INTEGER                      :: I, J, K

      PRINT *,'CHECKPOINT_GAI_COPY_FROM_TMP_CP : LT, -2 ',LT, -2

      IF ( NUMCP_GAI .EQ. -1 )  THEN
        WRITE(LU,*)  'CHECKPOINT_GAI_COPY_FROM_TMP_CP ::',
     &       ' CHECKPOINT SYSTEM NOT INTIALISED'
        CALL PLANTE(1)
        STOP
      ENDIF

      AVAIL  = CP_GAI(-2)%AVAIL   ! FRACTION OF EACH CLASS FOR EACH LAYER
      ES     = CP_GAI(-2)%ES      ! THICKNESS OF EACH CLASS ???

!        SEDIMENT COMPOSITION
      !CALL OS('X=Y     ',Y=CP_GAI(-2)%AVAI    ,X=AVAI) ! FRACTION OF EACH CLASS FOR THE TWO FIRST LAYERS
!        Active Layer Thickness
      !CALL OS('X=Y     ',Y=CP_GAI(-2)%ELAY    ,X=ELAY) ! ACTIVE LAYER THICKNESS
!        EVOLUTION
      CALL OS('X=Y     ',Y=CP_GAI(-2)%E       ,X=E)
!        Active Stratum Thickness
      !CALL OS('X=Y     ',Y=CP_GAI(-2)%ESTRAT  ,X=ESTRAT) ! 2ND LAYER THICKNESS
!        MEAN DIAMETER OF ACTIVE-LAYER
      CALL OS('X=Y     ',Y=CP_GAI(-2)%ACLADM  ,X=ACLADM) ! MEAN DIAMETER IN ACTIVE LAYER
!        BOTTOM FRICTION COEFFICIENT (CHEZY, NIKURADSE OR STICKLER)
      CALL OS('X=Y     ',Y=CP_GAI(-2)%CHESTR  ,X=CHESTR) ! FRICTION COEFFICIENT
!        BOTTOM ELEVATION
      CALL OS('X=Y     ',Y=CP_GAI(-2)%ZF      ,X=ZF) ! BED ELEVATIONS
!        NON ERODABLE (RIGID) BOTTOM ELEVATION
      CALL OS('X=Y     ',Y=CP_GAI(-2)%ZR      ,X=ZR) ! NON-ERODABLE BED ELEVATIONS
!        MAXIMUM EVOLUTION
      CALL OS('X=Y     ',Y=CP_GAI(-2)%EMAX    ,X=EMAX) ! VARIABLES E SUMMED U


!-----------------------------------------------------------------------

!$$$!     Simulation time
!$$$      AT = CP_GAI(-2)%AT

      RETURN
      END SUBROUTINE CHECKPOINT_GAI_COPY_FROM_TMP_CP


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!



      END MODULE AD_GAIA_CHECKPOINT

