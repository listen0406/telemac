!> @brief SETS THE FRICTION COEFFICIENT FOR GAIA.
!!
!! @param[in]     ACLADM    Mean diametr of active layer
!! @param[out]    CF        ADIMENSIONAL FRICTION COEFFICIENT
!! @param[out]    CFGA      GAIA ADIMENSIONAL FRICTION COEFFICIENT
!! @param[in]     CFGACALC  SPECIFIC GAIA FRICTION COMPUTATION OPTION
!! @param[in]     CHESTRGA  FRICTION LAW COEFFICIENTS
!! @param[in]     FFONGA    USER DEFINED INPUT FOR CHESTRGA
!! @param[in]     YAFV      IF YES FINITE VOLUMES
!! @param[in]     GRAV      GRAVITY
!! @param[in]     H         WATER DEPTH
!! @param[in]     HN        WATER DEPTH at step N
!! @param[in]     HOULE     Logical, wave effect or not
!! @param[in]     IKS       Flag, choice of bed roughness predictor
!! @param[in,out] KSP       Bed skin roughness
!! @param[in,out] KSR       Ripple bed roughness
!! @param[in]     KSPRATIO  Ratio between skin bed roughness and grain diameter
!! @param[in]     KARMAN    VON KARMAN CONSTANT
!! @param[in]     KFROTGA   FRICTION LAW ON BOTTOM
!! @param[in]     LT        LOOPCOUNT
!! @param[in]     NOMBLAY   NUMBER OF LAYERS
!! @param[in]     NMUD      NUMBER OF MUD CLASSES
!! @param[in]     NPOIN     NUMBER OF POINTS
!! @param[in]     NSAND     NUMBER OF SAND CLASSES
!! @param[in]     NSICLA    NUMBER OF SEDIMENT CLASSES
!! @param[in]     MESH      MESH STRUCTURE
!! @param[in,out] TEMP      WORK BIEF_OBJ STRUCTURE
!! @param[in]     TW        Wave period
!! @param[in]     U         X-COMPONENT OF VELOCITY
!! @param[in]     UW        Orbital wave velocity
!! @param[in]     V         Y-COMPONENT OF VELOCITY
!! @param[in]     VCE       WATER VISCOSITY
!! @param[in]     XMVE      Fluid density
!! @param[in]     XMVS      Sediment density
!! @param[in]     CODE      CALLED PROGRAM IN COUPLING
      SUBROUTINE FRICTION_GAIA
     & (H,HN,U,V,
     & CF,CHESTR,KFROTGA,FFONGA,CHESTRGA,
     & IKS,KSP,KSR,ACLADM,KSPRATIO,KSCALC,CFGACALC,
     & HOULE,XMVE,XMVS,VCE,GRAV,KARMAN,UW,TW,NSAND,
     & NMUD,NSICLA, NPOIN,NOMBLAY,TEMP,MESH,CODE,ZERO_GA,
     & ES,LT,CFGA)

      USE BIEF
      USE INTERFACE_GAIA, ONLY: KS_GAIA, MEAN_GRAIN_SIZE
      USE DECLARATIONS_GAIA, ONLY: KS_GAI=>KS, CF_GAI=>CF
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER,           INTENT(INOUT):: KFROTGA, IKS, NPOIN,LT
      INTEGER,           INTENT(IN)   :: NSICLA, NSAND, NOMBLAY, NMUD 
      LOGICAL,            INTENT(IN)  :: KSCALC, CFGACALC, HOULE
      DOUBLE PRECISION,  INTENT(IN)   :: GRAV,KARMAN,VCE,FFONGA
      DOUBLE PRECISION,  INTENT(IN)   :: KSPRATIO,ZERO_GA, XMVE,XMVS
      TYPE(BIEF_OBJ),    INTENT(INOUT):: TEMP,CHESTR,CHESTRGA,CFGA,CF
      TYPE(BIEF_OBJ),    INTENT(IN)   :: ACLADM, TW, UW
      TYPE(BIEF_OBJ),    INTENT(INOUT):: KSP,KSR
      TYPE(BIEF_OBJ),    INTENT(IN)   :: H,HN,U,V
      TYPE(BIEF_MESH),   INTENT(INOUT):: MESH
      CHARACTER(LEN=24),  INTENT(IN)  :: CODE
      DOUBLE PRECISION,   INTENT(INOUT)  :: ES(NPOIN,NOMBLAY)      
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
      DOUBLE PRECISION A
!
!     12.D0 WAS EXP(8.5*0.41)/EXP(1.D0)
!     11.036D0 IS EXP(8.5*0.40)/EXP(1.D0)
!     CONSIDERING THAT EXP(8.5*0.40) IS 30 INSTEAD OF 29.9641...
!     0.40 IS THE KARMAN CONSTANT THAT SHOULD BE PARAMETERISED SOMEWHERE
      DOUBLE PRECISION, PARAMETER :: CSTE=11.036D0
!
!-----------------------------------------------------------------------
!     At initialization call to mean grain size for ACLADM to be well
!     defined; this call is handled in gaia_prepare_step for the next 
!     steps
      IF(LT.EQ.0.AND.NMUD.EQ.0.AND.NSICLA.GT.1.AND.NSAND.GT.0) THEN
        CALL MEAN_GRAIN_SIZE
      ENDIF
!     Friction law parameter either:
!     -recomputed from bed features (KSCALC only when sand)
!     -or (with sand) recomputed to match friction (Nikuradse) and 
!      passed to hydro
!     -set from gaia parameter file    
!     -else (mud) unchanged
      IF (NSAND.GT.0) THEN
        CALL OS('X=CY    ', X=KSP, Y=ACLADM, C=KSPRATIO)
        CALL OS('X=CY    ', X=KSR, Y=ACLADM, C=KSPRATIO)
        IF (KSCALC) THEN
          CALL OS('X=N(Y,Z)',X=TEMP,Y=U,Z=V)
          CALL KS_GAIA(IKS,KS_GAI,KSP,KSR,KSPRATIO,HOULE,
     &                 GRAV,XMVE,XMVS,VCE,
     &                 H,ACLADM,TEMP,UW,TW,NPOIN)
          IF (.NOT.CFGACALC) KFROTGA = 5
          DO I = 1, NPOIN
            CHESTRGA%R(I)=KS_GAI%R(I)
            IF(ES(I,1).GT.0.D0) THEN
              CHESTR%R(I) = KS_GAI%R(I)
            ENDIF
          ENDDO
        ELSE
          DO I =1,NPOIN
            A = -KARMAN*SQRT(2.D0/MAX(CF%R(I),ZERO_GA))
            KS_GAI%R(I)=CSTE*H%R(I)*EXP(A)
            KS_GAI%R(I)=MAX(KS_GAI%R(I),KSP%R(I))
          ENDDO
        ENDIF
      ENDIF
      IF (CFGACALC) THEN
          CALL OS('X=C     ',X=CHESTRGA,C=FFONGA)
      ENDIF     
!     Then determination the friction coefficient:
!     - for set or KSCALC computed parameter -> applying friction law
      IF (((NSAND.GT.0).AND.(KSCALC)).OR.(CFGACALC)) THEN
        IF (CODE(1:9).EQ.'TELEMAC2D') THEN
          CALL OS('X=N(Y,Z)',X=TEMP,Y=U,Z=V)
          CALL FRICTION_CALC(1,CF%DIM1,KFROTGA,VCE,GRAV,KARMAN,
     &                       CHESTRGA,HN,HN,TEMP,CFGA)
          CALL FRICTION_CALC(1,CF%DIM1,5,VCE,GRAV,KARMAN,
     &                       KS_GAI,H,H,TEMP,CF_GAI)
        ELSEIF (CODE(1:9).EQ.'TELEMAC3D') THEN
          CALL COEFRO(CFGA,HN,U,V,KARMAN,KFROTGA,CHESTRGA,GRAV,MESH,
     &                TEMP,.FALSE.)
          CALL COEFRO(CF_GAI,H,U,V,KARMAN,5,KS_GAI,GRAV,MESH,
     &                TEMP,.FALSE.)
        ENDIF
      ELSE
!        CALL OV('X=Y     ', X=CFGA%R, Y=CF%R, DIM1=CF%DIM1)
!        CALL OV('X=Y     ', X=CF_GAI%R, Y=CF%R, DIM1=CF%DIM1)
        DO I =1,NPOIN
          CFGA%R(I) = CF%R(I)
          CF_GAI%R(I) = CF%R(I)
        ENDDO
      ENDIF
!     Last possibility: user defined friction coefficient
      CALL USER_CFGA(CFGA)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
