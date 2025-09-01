!> @brief PREPARES SOURCE TERMS FOR DIFFUSION OF TRACERS.
!!
!! @param[in,out] S0U    EXPLICIT SOURCE TERMS ON VELOCITIES U
!! @param[in,out] S0V    EXPLICIT SOURCE TERMS ON VELOCITIES V
!! @param[in,out] S0W    EXPLICIT SOURCE TERMS ON VELOCITIES W
!! @param[in,out] S1U    IMPLICIT SOURCE TERMS ON VELOCITIES U
!! @param[in,out] S1V    IMPLICIT SOURCE TERMS ON VELOCITIES V
!! @param[in,out] S1W    IMPLICIT SOURCE TERMS ON VELOCITIES W
!! @param[in]     UN3    COMPONENTS OF VELOCITY AT PREVIOUS TIME STEP
!! @param[in]     VN3    COMPONENTS OF VELOCITY AT PREVIOUS TIME STEP
!! @param[in]     WSN3   SIGMA-TRANSFORMED VERTICAL VELOCITY COMPONENT
!! @param[in]     WN3    COMPONENTS OF VELOCITY AT PREVIOUS TIME STEP
!! @param[in]     VOLU   VOLUME AROUND POINTS AT TIME N+1
!! @param[in]     VOLUN  VOLUME AROUND POINTS AT TIME N
!! @param[in,out] T3     WORK ARRAY: NOT USED
!! @param[in]     NPOIN3 NUMBER OF POINTS IN THE MESH
!! @param[in]     NTRAC  NUMBER OF TRACERS
!! @param[in]     LT     ITERATION NUMBER
!! @param[in]     AT     TIME
!! @param[in]     DT     TIME STEP
!! @param[in]     PRIVE  BLOCK OF ARRAYS FOR USER
!! @param[in]     NONHYD LOGICAL FOR NON-HYDROSTATIC OPTION
!! @param[in]     NPOIN2 NUMBER OF POINTS IN 2D
!! @param[in]     NSCE   NUMBER OF GIVEN POINTS FOR SOURCES
!! @param[in]     ISCE   NODE ADRESSES IN 2D MESH FOR SOURCES
!! @param[in]     KSCE   NUMBER OF PLANE FOR SOURCES
!! @param[in]     QSCE   WATER DISCHARGE OF SOURCES
!! @param[in]     USCE   VELOCITY FOR SOURCE
!! @param[in]     VSCE   VELOCITY FOR SOURCE
!! @param[in]     MAXSCE MAXIMUM NUMBER OF SOURCES
      SUBROUTINE SOURCE
     & (S0U,S0V,S0W,S1U,S1V,S1W,
     &  UN3,VN3,WSN3,WN3,
     &  VOLU,VOLUN,T3,NPOIN3,NTRAC,LT,AT,DT,PRIVE,NONHYD,
     &  NPOIN2,NSCE,ISCE,KSCE,QSCE,USCE,VSCE,MAXSCE)
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)           :: NPOIN3, NTRAC, LT, MAXSCE
!
      TYPE(BIEF_OBJ), INTENT(IN)    :: UN3, VN3, WSN3, WN3
      TYPE(BIEF_OBJ), INTENT(INOUT) :: S0U, S0V, S1U, S1V, S0W, S1W
      TYPE(BIEF_OBJ), INTENT(INOUT) :: T3
      TYPE(BIEF_OBJ), INTENT(IN)    :: VOLU, VOLUN,PRIVE
!
      DOUBLE PRECISION, INTENT(IN)  :: AT,DT
      LOGICAL, INTENT(IN)           :: NONHYD
!
      INTEGER, INTENT(IN)           :: NPOIN2
      INTEGER, INTENT(IN)           :: NSCE
      INTEGER, INTENT(IN)           :: ISCE(NSCE)
      INTEGER, INTENT(IN)           :: KSCE(NSCE)
      DOUBLE PRECISION, INTENT(IN)  :: QSCE(NSCE)
      DOUBLE PRECISION, INTENT(IN)  :: USCE(NSCE)
      DOUBLE PRECISION, INTENT(IN)  :: VSCE(NSCE)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!-----------------------------------------------------------------------
!
!     BEWARE : BE SURE TO DO S0U = S0U + YOUR SOURCE TERMS
!              BECAUSE S0U HAS ALREADY BEEN INITIALISED IN TRISOU
!
!
!     INITIALISES OTHER SOURCE TERMS
!
      S1U%TYPR='0'
      S1V%TYPR='0'
      IF(NONHYD) THEN
        S0W%TYPR='0'
        S1W%TYPR='0'
      ENDIF

      CALL USER_SOURCE
     & (S0U,S0V,S0W,S1U,S1V,S1W,
     &  UN3,VN3,WSN3,WN3,
     &  VOLU,VOLUN,T3,NPOIN3,NTRAC,LT,AT,DT,PRIVE,NONHYD,
     &  NPOIN2,NSCE,ISCE,KSCE,QSCE,USCE,VSCE,MAXSCE)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
