!                       ******************
                        SUBROUTINE CDL_ROE
!                       ******************
     &(NPTFR,NBOR,LIMPRO,KDIR,KDDL,KNEU,WINF,XNEBOR,YNEBOR,FLUX,W,G,
     & FLBOR,NPOIN,FLUHBTEMP,NTRAC)
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!>@brief    Compute boundary fluxes for Roe scheme
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param  [in]      FLBOR      IN AND OUT WATER MASS FLUX
!>@param  [in,out]  FLUHBTEMP  BORD FLUX FOR TRACER
!>@param  [in,out]  FLUX       FLUX
!>@param  [in]      G          GRAVITY CONSTANT
!>@param  [in]      KDDL       CONVENTION FOR FREE POINTS (BC)
!>@param  [in]      KDIR       CONVENTION FOR DIRICHLET POINTS
!>@param  [in]      KNEU       CONVENTION NEUMANN POINTS
!>@param  [in]      LIMPRO     TYPES OF BOUNDARY CONDITION
!>@param  [in]      NBOR       GLOBAL INDICES FOR BORD NODES
!>@param  [in]      NPOIN      TOTAL NUMBER OF NODES
!>@param  [in]      NPTFR      NUMBER OF BOUNDARY POINT
!>@param  [in]      NTRAC      NUMBER OF TRACERS
!>@param  [in]      W          WORKING TABLE CONTAINING H,HU,HV
!>@param  [in,out]  WINF       BOUNDARY CONDITIONS COMPUTED BY BORD
!>@param  [in]      XNEBOR     NORMAL TO BOUNDARY POINTS
!>@param  [in]      YNEBOR     NORMAL TO BOUNDARY POINTS
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_TELEMAC2D, EX_CDL_ROE => CDL_ROE
      IMPLICIT NONE
!
      INTEGER, INTENT(IN) :: NPTFR,NBOR(NPTFR),LIMPRO(NPTFR,6),KDIR
      INTEGER, INTENT(IN)             :: KDDL,KNEU,NPOIN,NTRAC
      DOUBLE PRECISION, INTENT(IN)    :: XNEBOR(2*NPTFR)
      DOUBLE PRECISION, INTENT(IN)    :: YNEBOR(2*NPTFR),W(3,NPOIN),G
      DOUBLE PRECISION, INTENT(INOUT) :: FLUX(NPOIN,3),WINF(3,NPTFR)
      TYPE(BIEF_OBJ) , INTENT(INOUT)  :: FLUHBTEMP
      TYPE(BIEF_OBJ), INTENT(INOUT)   :: FLBOR
!
      INTEGER :: K,NB,INDIC,IEL,ITRAC
      DOUBLE PRECISION :: EPS,HJ,HI,UI,UJ,VI,VJ,RNORM,CT,PRI,USN
      DOUBLE PRECISION :: FLULOC(3),FLUENT,FLUSORT,INFLOW,OUTFLOW
      DOUBLE PRECISION :: XN,YN,PI,R,R1,RLAMB0
!
      EPS = 1.D-6
!
      DO K = 1 , NPTFR
!
!       IF H IS FREE OR INFLOW IS FREE
        IF(LIMPRO(K,1).EQ.KDDL.OR.LIMPRO(K,2).EQ.KDDL) THEN
          IEL = NBOR(K)
          XN = XNEBOR(K)
          YN = YNEBOR(K)
          HJ = W(1,IEL)
          IF(HJ.GT.EPS) THEN
            UJ = W(2,IEL)/HJ
            VJ = W(3,IEL)/HJ
            R  =  UJ*XN + VJ*YN-2.D0*SQRT(G*HJ)
            R1 =  UJ*XN + VJ*YN+2.D0*SQRT(G*HJ)
!
!           IF IN/OUTFLOW IMPOSED
            IF(LIMPRO(K,2).EQ.KDIR) THEN
!
!             Q GIVEN ; COMPUTES H FOR A SUBCRITICAL ENTRY
              RLAMB0 = UJ*XN + VJ*YN
              IF ( RLAMB0.LE.0.D0) THEN
                PI = -R+RLAMB0
                HI = (PI**2/4.D0)/G
                UI = WINF(2,K)/HI
                VI = WINF(3,K)/HI
                WINF(1,K) = HI
              ENDIF
            ENDIF
!
!           IF H IMPOSED
            IF(LIMPRO(K,1).EQ.KDIR) THEN
!
!             H GIVEN ; COMPUTES Q FOR A SUBCRITICAL OUTFLOW
              HI = WINF(1,K)
!
              RLAMB0 = UJ*XN + VJ*YN
              IF (RLAMB0.GE.-0.0001D0) THEN
                UI = (R1-2.D0*SQRT(G*HI))*XN
                VI = (R1-2.D0*SQRT(G*HI))*YN
                WINF(2,K) = UI*HI
                WINF(3,K) = VI*HI
              ENDIF
            ENDIF
          ENDIF
!
        ENDIF
!
      ENDDO !  K
!
! 3. COMPUTE FLUXES AT THE BOUNDARIES
!     START AT ZERO
      FLUSORT = 0.D0
      FLUENT  = 0.D0
!
! ====>   INLET FLUX
!
      DO K = 1 , NPTFR
!
        NB = NBOR(K)
        INDIC = 0
!
        IF(LIMPRO(K,1).EQ.KDIR.OR.LIMPRO(K,1).EQ.KDDL) THEN
!
!
!+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
!+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
!
!   --->    INTERMEDIATE COMPUTATIONS
!           -------------------------------
!
!         IF H IMPOSED
          IF(LIMPRO(K,1).EQ.KDIR) THEN
            HJ = WINF(1,K)
            IF(HJ.GT.EPS) THEN
              UJ = WINF(2,K) / HJ
              VJ = WINF(3,K) / HJ
            ELSE
              HJ = 0.D0
              UJ = 0.D0
              VJ = 0.D0
              INDIC = INDIC+1
            ENDIF
            HI = W(1,NB)
            IF(HI.GT.EPS) THEN
              UI = W(2,NB) / HI
              VI = W(3,NB) / HI
            ELSE
              HI = 0.D0
              UI = 0.D0
              VI = 0.D0
              INDIC = INDIC+1
            ENDIF
            XN = XNEBOR(K)
            YN = YNEBOR(K)
            RNORM = SQRT( XNEBOR(K+NPTFR)**2 + YNEBOR(K+NPTFR)**2 )
!
            IF(INDIC.LT.2) THEN
              CALL FLUX_CHOICE(0,HI,HJ,HI,HJ,UI,UJ,VI,VJ,0.D0,0.D0,XN,
     &                         YN,FLULOC,FLULOC,G,HI,HJ,UI,UJ,0.D0,0.D0)
              OUTFLOW = FLULOC(1)*RNORM
              FLUSORT = FLUSORT + OUTFLOW
              FLBOR%R(K)=OUTFLOW
            ELSE
              FLULOC(1)= 0.D0
              FLULOC(2)= 0.D0
              FLULOC(3)= 0.D0
              FLBOR%R(K)=0.0D0
            ENDIF
!
! RA: LIMPRO .NE. KDIR
          ELSE
            HI = WINF(1,K)
            IF(HI.GT.EPS) THEN
             UI = WINF(2,K) / HI
             VI = WINF(3,K) / HI
            ELSE
             HI = 0.D0
             UI = 0.D0
             VI = 0.D0
             INDIC = INDIC+1
            ENDIF
            HJ = W(1,NB)
            IF(HJ.GT.EPS) THEN
             UJ = W(2,NB) / HJ
             VJ = W(3,NB) / HJ
            ELSE
             HJ = 0.D0
             UJ = 0.D0
             VJ = 0.D0
             INDIC = INDIC+1
            ENDIF
            XN = XNEBOR(K)
            YN = YNEBOR(K)
            RNORM = SQRT( XNEBOR(K+NPTFR)**2 + YNEBOR(K+NPTFR)**2 )
!
            IF(INDIC.LT.2) THEN
             CALL FLUX_CHOICE(0,HJ,HI,HJ,HI,UJ,UI,VJ,VI,0.D0,0.D0,XN,YN,
     &                    FLULOC,FLULOC,G,HI,HJ,UI,UJ,0.D0,0.D0)
! RA
             INFLOW = FLULOC(1)*RNORM
             FLUENT = FLUENT + INFLOW
             FLBOR%R(K)=INFLOW
!
            ELSE
             FLULOC(1)= 0.D0
             FLULOC(2)= 0.D0
             FLULOC(3)= 0.D0
             FLBOR%R(K)=0.0D0
            ENDIF
          ENDIF
!
          FLUX(NB,1)=FLUX(NB,1)-FLULOC(1)*RNORM
          FLUX(NB,2)=FLUX(NB,2)-FLULOC(2)*RNORM
          FLUX(NB,3)=FLUX(NB,3)-FLULOC(3)*RNORM
!
!         TRACERS
          IF(NTRAC.GT.0) THEN
            DO ITRAC=1,NTRAC
              FLUHBTEMP%ADR(ITRAC)%P%R(K) = FLULOC(1)*RNORM
            ENDDO
          ENDIF
!
!------
! 5. FLUX AT THE BOUNDARY
!------
!
        ELSEIF(LIMPRO(K,1).EQ.KNEU) THEN
!
!
          IF(W(1,NB).GT.0.) THEN
            PRI =G*( W(1,NB)*W(1,NB))/2.D0
            USN = (W(2,NB)*XNEBOR(K)+W(3,NB)*YNEBOR(K))/W(1,NB)
            CT = SQRT(G*W(1,NB))
!
            IF((USN+2.D0*CT).LE.0.D0) THEN
              PRI =0.D0
            ELSEIF(((USN+2.D0*CT).GE.0.D0) .AND. (USN.LE.0.D0)) THEN
              PRI = PRI * (1.D0 +  USN / 2.D0 / CT)
     &                  * (1.D0 +  USN / 2.D0 / CT)
     &                  * (1.D0 +  USN / 2.D0 / CT)
     &                  * (1.D0 +  USN / 2.D0 / CT)
!
            ELSEIF(USN.GE.0.D0) THEN
              PRI = PRI*(1.D0 + 2.D0 * USN / CT)
            ENDIF
!
            FLUX(NB,2) = FLUX(NB,2) - XNEBOR(K+NPTFR) * PRI
            FLUX(NB,3) = FLUX(NB,3) - YNEBOR(K+NPTFR) * PRI
          ENDIF
!
        ENDIF
      ENDDO ! K
!
!-----------------------------------------------------------------------
!
      RETURN
      END
