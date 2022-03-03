!                    ***************************
                      SUBROUTINE CALCS3D_MICROPOL_1
!                    **************************
     & (NPOIN2,BTABOF,TN,CF,UN,VN,
     &  T2_1,DEBUG)
!
!
!***********************************************************************
! TELEMAC2D   V8P3                                        03/03/2022
!***********************************************************************
!
!brief    COMPUTES SOURCE TERMS FOR MICROPOL WAQ PROCESS IN 3D
!          FOR SEDIMENT EROSION IN THE WATER COLUMN
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| CCSEDIM        |-->| CONSTANT OF EXPONENTIAL DESINTEGRATION
!| CDISTRIB       |-->| COEFFICIENT OF DISTRIBUTION (KD)
!| DEBUG          |-->| IF NE.0 THEN DEBUG MODE
!| DT             |-->| TIME STEP
!| ERO            |-->| EROSION RATE
!| KDESORP        |-->| KINETIC CONSTANT OF  DESORPTION
!| NPOIN          |-->| TOTAL NUMBER OF MESH NODES
!| TAUB           |-->| BED SHEAR
!| TAUR           |-->| SEDIMENTATION CRITICAL STRESS
!| TEXP           |<--| EXPLICIT SOURCE TERMS OF TRACERS
!| TIMP           |<--| IMPLICIT SOURCE TERMS OF TRACERS
!| TN             |-->| TRACERS
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL
      USE DECLARATIONS_WAQTEL,ONLY:ERO,TAUR,
     &  RO0,
     &  IND_SF,IND_CSS,IND_SS,RS
      USE INTERFACE_WAQTEL,EX_CALCS3D_MICROPOL_1 => CALCS3D_MICROPOL_1
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER          , INTENT(IN   ) :: NPOIN2
      INTEGER          , INTENT(IN   ) :: DEBUG
      TYPE(BIEF_OBJ)   , INTENT(IN   ) :: TN,CF,UN,VN
      TYPE(BIEF_OBJ)   , INTENT(INOUT) :: BTABOF
      TYPE(BIEF_OBJ)   , INTENT(INOUT) :: T2_1
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     LOCAL VARIABLES
      INTEGER                     :: I
      DOUBLE PRECISION, PARAMETER :: EPS=1.D-3
!     DOUBLE PRECISION            :: CC
!
!-----------------------------------------------------------------------
!
      IF(DEBUG.GT.0)WRITE(LU,*)'IN MICROPOL3D, STEP 0'
!
!     =======================================
!     PRELIMINARY COMPUTATIONS
!     =======================================
!
      IF(DEBUG.GT.0)WRITE(LU,*)'IN MICROPOL3D, STEP 1'

!
!     BED SHEAR STRESS (TAUB-STOCKED IN T2_1==>2D TABLE)
!
      CALL TAUB_WAQTEL(CF,RO0,T2_1,NPOIN2,UN,VN)
      IF(DEBUG.GT.0)WRITE(LU,*)'TAUB = ',T2_1%R(10)
!
!     DEPOTION PROBABILITY (SED): STOCKED IN SED==>2D TABLE
!
!     CALL DEPOS_FX(SED,T2_1,TN%ADR(IND_SS)%P,TAUS,VITCHU_WAQ,NPOIN2)
!
!     EROSION FLUX (RS): STOCKED IN RS ==> 2D TABLE
!
      CALL EROSION_FX(RS,T2_1,TN%ADR(IND_SF)%P,TAUR,ERO,1.D-10,
     &                NPOIN2)
!
      IF(DEBUG.GT.0)WRITE(LU,*)'IN MICROPOL3D_1, STEP 1'
      IF(DEBUG.GT.0)WRITE(LU,*)'RS = ',RS%R(10)
      IF(DEBUG.GT.0)WRITE(LU,*)'UN = ',UN%R(10)
      IF(DEBUG.GT.0)WRITE(LU,*)'VN = ',VN%R(10)
      IF(DEBUG.GT.0)WRITE(LU,*)'SF = ',TN%ADR(IND_SF)%P%R(10)
      IF(DEBUG.GT.0)WRITE(LU,*)'TAUR = ',TAUR
      IF(DEBUG.GT.0)WRITE(LU,*)'ERO = ',ERO
!     
!     =======================================
!     LET'S NOW COMPUTE SOURCE TERMS
!     =======================================
!
!     FIRST TRACER: SUSPENDED LOAD [SS] (IND_SS)
!
!     BED SOURCES
!      DO I=1,NPOIN2
!        TEXP%ADR(IND_SS)%P%R(I)=T2_3%R(I)-SED%R(I)
!      ENDDO
!      CALL OVD('X=Y/Z   ',TEXP%ADR(IND_SS)%P%R,TEXP%ADR(IND_SS)%P%R,
!     &         ZPROP%R,0.D0,NPOIN2,2,0.D0,EPS                      )
      DO I=1,NPOIN2
        BTABOF%ADR(IND_SS)%P%R(I)=RS%R(I)         
      ENDDO
      RETURN
      END
!
