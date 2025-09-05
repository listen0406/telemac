!                   ************************
                    SUBROUTINE FRICTION_GAIA
!                   ************************
!
     & (H,U,V,
     & CF,CHESTR,KFROTGA,FFONGA,CHESTRGA,
     & IKS,KSP,KSR,ACLADM,KSPRATIO,KSCALC,CFGACALC,
     & HOULE,XMVE,XMVS,VCE,GRAV,KARMAN,UW,TW,NSAND,
     & NPOIN,NOMBLAY,Temp,MESH,CODE,ZERO_GA,ES,
     & CFGA)
!
!***********************************************************************
! TELEMAC2D   V9P0
!***********************************************************************
!
!brief    SETS THE FRICTION COEFFICIENT FOR GAIA.
!code

!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| ACLADM         |-->| Mean diametr of active layer
!| CF             |<--| ADIMENSIONAL FRICTION COEFFICIENT
!| CFGA           |<--| GAIA ADIMENSIONAL FRICTION COEFFICIENT
!| CFGACALC       |-->| SPECIFIC GAIA FRICTION COMPUTATION OPTION
!| CHESTRGA       |-->| FRICTION LAW COEFFICIENTS
!| FFONGA         |-->| USER DEFINED INPUT FOR CHESTRGA
!| YAFV           |-->| IF YES FINITE VOLUMES
!| GRAV           |-->| GRAVITY
!| H              |-->| WATER DEPTH
!| HOULE          |-->| Logical, wave effect or not
!| IKS            |-->| Flag, choice of bed roughness predictor
!| KSP            |<->| Bed skin roughness
!| KSR            |<->| Ripple bed roughness
!| KSPRATIO       |-->| Ratio between skin bed roughness and grain diameter
!| KARMAN         |-->| VON KARMAN CONSTANT
!| KFROTGA        |-->| FRICTION LAW ON BOTTOM
!| NPOIN          |-->| NUMBER OF POINTS
!| MESH           |-->| MESH STRUCTURE
!| Temp           |<->| WORK BIEF_OBJ STRUCTURE
!| TW             |-->| Wave period
!| U              |-->| X-COMPONENT OF VELOCITY
!| UW             |-->| Orbital wave velocity
!| V              |-->| Y-COMPONENT OF VELOCITY
!| VCE            |-->| WATER VISCOSITY
!| XMVE           |-->| Fluid density
!| XMVS           |-->| Sediment density
!| CODE           |-->| CALLED PROGRAM IN COUPLING
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!
      USE BIEF
      USE INTERFACE_GAIA, ONLY: KS_GAIA
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER,           INTENT(INOUT):: KFROTGA
      INTEGER,           INTENT(IN)   :: NPOIN, NSAND, NOMBLAY, IKS
      LOGICAL,            INTENT(IN)  :: KSCALC, CFGACALC, HOULE
      DOUBLE PRECISION,  INTENT(IN)   :: GRAV,KARMAN,VCE,FFONGA
      DOUBLE PRECISION,  INTENT(IN)   :: KSPRATIO,ZERO_GA, XMVE,XMVS
      TYPE(BIEF_OBJ),    INTENT(INOUT):: Temp,CHESTR,CHESTRGA,CFGA,CF
      TYPE(BIEF_OBJ),    INTENT(IN)   :: ACLADM, TW, UW
      TYPE(BIEF_OBJ),    INTENT(INOUT):: KSP,KSR
      TYPE(BIEF_OBJ),    INTENT(IN)   :: H,U,V
      TYPE(BIEF_MESH),   INTENT(INOUT):: MESH
      CHARACTER(LEN=24),  INTENT(IN)  :: CODE
      DOUBLE PRECISION,   INTENT(INOUT)  :: ES(NPOIN,NOMBLAY)      
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER                     :: I
      DOUBLE PRECISION            :: A
!
!     12.D0 WAS EXP(8.5*0.41)/EXP(1.D0)
!     11.036D0 IS EXP(8.5*0.40)/EXP(1.D0)
!     CONSIDERING THAT EXP(8.5*0.40) IS 30 INSTEAD OF 29.9641...
!     0.40 IS THE KARMAN CONSTANT THAT SHOULD BE PARAMETERISED SOMEWHERE
      DOUBLE PRECISION, PARAMETER :: CSTE=11.036D0
!
! +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

!
!-----------------------------------------------------------------------
!     Friction law parameter either:
!     -set from gaia parameter file
!     -recomputed from bed features (KSCALC only when sand)
!     -or (with sand) recomputed to match friction (Nikuradse) and passed to hydro
!     -else (mud) unchanged                                
      IF (CFGACALC) THEN
          CALL OS('X=C     ',X=CHESTRGA,C=FFONGA)
      ELSEIF (NSAND.GT.0) THEN
        IF (KSCALC) THEN
          CALL OS('X=CY    ', X=KSP, Y=ACLADM, C=KSPRATIO)
          CALL OS('X=CY    ', X=KSR, Y=ACLADM, C=KSPRATIO)
          CALL OS('X=N(Y,Z)',X=Temp,Y=U,Z=V)
          CALL KS_GAIA(IKS,CHESTRGA,KSP,KSR,KSPRATIO,HOULE,
     &                 GRAV,XMVE,XMVS,VCE,
     &                 H,ACLADM,Temp,UW,TW,NPOIN)

!          CALL KS_GAIA(GRAV,VCE,H,Temp,NPOIN,CHESTRGA,KSP,KSR,
!     &               KSPRATIO,ACLADM)
!          CALL OV('X=Y     ', X=CHESTRGA%R, Y=KS%R, DIM1=KS%DIM1)
          KFROTGA = 5
        ELSE
          CALL OS('X=CY    ', X=KSP, Y=ACLADM, C=KSPRATIO)
          DO I =1,NPOIN
            A = -KARMAN*SQRT(2.D0/MAX(CF%R(I),ZERO_GA))
            CHESTRGA%R(I)=CSTE*H%R(I)*EXP(A)
            CHESTRGA%R(I)=MAX(CHESTRGA%R(I),KSP%R(I))
            IF(ES(I,1).GT.0.D0) THEN
              CHESTR%R(I) = CHESTRGA%R(I)
            ENDIF
          ENDDO
        ENDIF
      ENDIF     
!     Then determination the friction coefficient:
!     - for set or KSCALC computed parameter -> applying friction law
!     - in KSCALC then coefficient is sent back to hydro    
      IF ((KSCALC).OR.(CFGACALC)) THEN        
        IF (CODE(1:9).EQ.'TELEMAC2D') THEN
          CALL OS('X=N(Y,Z)',X=Temp,Y=U,Z=V)
          CALL FRICTION_CALC(1, CF%DIM1, KFROTGA, VCE, GRAV,
     &                   KARMAN, CHESTRGA, H, H, Temp, CFGA)     
        ELSEIF (CODE(1:9).EQ.'TELEMAC3D') THEN
          CALL COEFRO(CFGA,H,U,V,KARMAN,KFROTGA,CHESTRGA,GRAV,MESH,
     &              Temp,.FALSE.)
        ENDIF
        IF (KSCALC) THEN 
          CALL OV('X=Y     ', X=CF%R, Y=CFGA%R, DIM1=CF%DIM1)
        ENDIF
      ELSE
        CALL OV('X=Y     ', X=CFGA%R, Y=CF%R, DIM1=CF%DIM1)
      ENDIF
!     Last possibility: user defined friction coefficient
      CALL USER_CFGA(CFGA)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
