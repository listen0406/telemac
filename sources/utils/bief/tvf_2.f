!> @brief As TVF, computes the new value of tracer in a sub-iteration,
!!        but here based on contributions per point, not on fluxes.
!!
!! @param[in,out] F        VALUES OF F AT TIME N+1 OF SUB-ITERATION
!! @param[in]     FSTAR    VALUE OF THE PREDICTOR
!! @param[in]     FC       VALUES OF F AT TIME N OF SUB-ITERATION
!! @param[in]     VOLU2D
!! @param[in]     UNSV2D   INVERSE OF INTEGRALS OF TEST FUNCTIONS
!! @param[in]     DT       TIME-STEP
!! @param[in]     FXBOR    FLUXES ON BOUNDARIES
!! @param[in]     FXBORPAR FLUXES ON BOUNDARIES (DEFINED ON ALL DOMAIN
!!                         AND ASSEMBLED IN PARALLEL)
!! @param[in]     FBOR     VALUES OF F AT THE PRESCRIBED BOUNDARIES
!! @param[in]     SMH      SOURCE TERM IN CONTINUITY EQUATION
!! @param[in]     YASMH    IF YES, SMH MUST BE TAKEN INTO ACCOUNT
!! @param[in]     FSCEXP   EXPLICIT SOURCE TERM FOR F
!! @param[in]     NPOIN    NUMBER OF POINTS
!! @param[in]     NPTFR    NUMBER OF BOUNDARY POINTS
!! @param[in]     NBOR     GLOBAL NUMBER OF BOUNDARY POINTS
!! @param[in]     LIMTRA   TECHNICAL BOUNDARY CONDITIONS FOR TRACERS
!! @param[in]     KDIR     CONVENTION FOR DIRICHLET POINT
!! @param[in]     KDDL     CONVENTION FOR DEGREE OF FREEDOM
!! @param[in]     OPTSOU   TYPE OF SOURCES
!!                         1: NORMAL
!!                         2: DIRAC
!! @param[in]     HLIN     WATER DEPTH AT TIME N+1
!!                         (WITH LINEAR INTERPOLATION IN TIME BETWEEN
!!                         HN AND H)
!! @param[in]     IOPT2    0: CONSERVATIVE ADVECTION FIELD
!!                         1: NON CONSERVATIVE ADVECTION FIELD
!! @param[in,out] FLBORTRA FLUX OF TRACER AT THE BOUNDARIES
!! @param[in]     SURNIT   SURNIT=1/NIT
!! @param[in]     RAIN     IF YES: RAIN OR EVAPORATION
!! @param[in]     PLUIE    RAIN OR EVAPORATION, IN M/S
!! @param[in]     TRAIN    VALUE OF TRACER IN RAIN
!! @param[in]     PHI_I    CONTRIBUTIONS PER POINT
!! @param[in]     TETAFCOR SEMI_IMPLICITATION COEFFICIENT
!!                         (CASE OF PREDICTOR CORRECTOR)
!! @param[in]     MASS_BAL IF YES, ALL TERMS FOR MASS BALANCE
!!                         WILL BE COMPUTED
!! @param[in,out] MASSOU   ADDED MASS BY SOURCE TERMS
      SUBROUTINE TVF_2
     &(F,FSTAR,FC,VOLU2D,UNSV2D,DT,FXBOR,FXBORPAR,FBOR,SMH,YASMH,FSCEXP,
     & NPOIN,NPTFR,NBOR,LIMTRA,KDIR,KDDL,OPTSOU,HLIN,
     & IOPT2,FLBORTRA,SURNIT,RAIN,PLUIE,TRAIN,PHI_I,TETAFCOR,
     & MASS_BAL,MASSOU)
!
      USE BIEF, EX_TVF_2 => TVF_2
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NPOIN,NPTFR,KDIR,KDDL
      INTEGER, INTENT(IN)             :: OPTSOU,IOPT2
      INTEGER, INTENT(IN)             :: NBOR(NPTFR),LIMTRA(NPTFR)
      DOUBLE PRECISION, INTENT(IN)    :: DT,SURNIT,TRAIN,TETAFCOR
      DOUBLE PRECISION, INTENT(INOUT) :: FLBORTRA(NPTFR),MASSOU
      DOUBLE PRECISION, INTENT(INOUT) :: F(NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: FXBOR(NPTFR)
      DOUBLE PRECISION, INTENT(IN)    :: FC(NPOIN),HLIN(NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: SMH(NPOIN),UNSV2D(NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: VOLU2D(NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: PLUIE(*)
      DOUBLE PRECISION, INTENT(IN)    :: FSCEXP(NPOIN),FSTAR(NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: FBOR(NPTFR),FXBORPAR(NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: PHI_I(NPOIN)
      LOGICAL, INTENT(IN)             :: YASMH,RAIN,MASS_BAL
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,N
!
!-----------------------------------------------------------------------
!
      IF(IOPT2.NE.0) THEN
        WRITE(LU,*) 'TVF_2: UNKNOWN IOPT2 OPTION'
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
!     INTERNAL FLUXES
!
!-----------------------------------------------------------------------
!
      DO I=1,NPOIN
        F(I)=F(I)-(DT/HLIN(I))*UNSV2D(I)*PHI_I(I)
      ENDDO
!
!-----------------------------------------------------------------------
!
!     SOURCE TERMS
!
!-----------------------------------------------------------------------
!
      IF(YASMH) THEN
        IF(OPTSOU.EQ.1) THEN
          DO I=1,NPOIN
            F(I)=F(I)+DT/HLIN(I)*SMH(I)
     &          *(FSCEXP(I)-TETAFCOR*FSTAR(I)-(1.D0-TETAFCOR)*FC(I))
          ENDDO
        ELSEIF(OPTSOU.EQ.2) THEN
          DO I=1,NPOIN
            F(I)=F(I)+DT/HLIN(I)*UNSV2D(I)*SMH(I)
     &          *(FSCEXP(I)-TETAFCOR*FSTAR(I)-(1.D0-TETAFCOR)*FC(I))
          ENDDO
        ENDIF
        IF(MASS_BAL) THEN
          IF(OPTSOU.EQ.1) THEN
            DO I=1,NPOIN
              IF(SMH(I).GT.0.D0) THEN
                MASSOU=MASSOU+DT*VOLU2D(I)*SMH(I)*FSCEXP(I)
              ELSE
                MASSOU=MASSOU+DT*VOLU2D(I)*SMH(I)
     &                *(TETAFCOR*FSTAR(I)+(1.D0-TETAFCOR)*FC(I))
              ENDIF
            ENDDO
          ELSEIF(OPTSOU.EQ.2) THEN
            DO I=1,NPOIN
              IF(SMH(I).GT.0.D0) THEN
                MASSOU=MASSOU+DT*SMH(I)*FSCEXP(I)
              ELSE
                MASSOU=MASSOU+DT*SMH(I)
     &                *(TETAFCOR*FSTAR(I)+(1.D0-TETAFCOR)*FC(I))
              ENDIF
            ENDDO
          ENDIF
        ENDIF
      ENDIF
!
!-----------------------------------------------------------------------
!
!     RAIN-EVAPORATION
!
!-----------------------------------------------------------------------
!
      IF(RAIN) THEN
        DO I=1,NPOIN
          IF(PLUIE(I).GT.0.D0) THEN
!           REAL RAIN, VALUE IN RAIN CONSIDERED...
            F(I)=F(I)+DT/HLIN(I)*PLUIE(I)
     &          *(TRAIN-TETAFCOR*FSTAR(I)-(1.D0-TETAFCOR)*FC(I))
          ELSE
!           EVAPORATION, VALUE IN RAIN NOT CONSIDERED...
            F(I)=F(I)+DT/HLIN(I)*PLUIE(I)
     &          *(     -TETAFCOR*FSTAR(I)-(1.D0-TETAFCOR)*FC(I))
          ENDIF
        ENDDO
      ENDIF
!
!-----------------------------------------------------------------------
!
!     BOUNDARIES
!
!-----------------------------------------------------------------------
!
!     ON THE DIRICHLET BOUNDARIES, FLUX TERMS TAKEN INTO ACCOUNT
!     ON OTHERS, FBOR IS TAKEN AS FN, SO NO CONTRIBUTION
!     FC : FN AT THE PREDICTOR STEP
!
      DO I=1,NPTFR
        IF(LIMTRA(I).EQ.KDIR) THEN
          N=NBOR(I)
          F(N)=F(N)-DT/HLIN(N)*UNSV2D(N)*FXBORPAR(N)*
     &                 (FBOR(I)-(1.D0-TETAFCOR)*FC(N)-TETAFCOR*FSTAR(N))
        ENDIF
      ENDDO
      IF(MASS_BAL) THEN
        DO I=1,NPTFR
          IF(LIMTRA(I).EQ.KDIR) THEN
            FLBORTRA(I)=FLBORTRA(I)+FXBOR(I)*FBOR(I)*SURNIT
          ELSEIF(LIMTRA(I).EQ.KDDL) THEN
            N=NBOR(I)
            FLBORTRA(I)=FLBORTRA(I)
     &        +FXBOR(I)*((1.D0-TETAFCOR)*FC(N)+TETAFCOR*FSTAR(N))*SURNIT
          ENDIF
        ENDDO
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END

