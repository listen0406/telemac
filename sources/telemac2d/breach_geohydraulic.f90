SUBROUTINE BREACH_GEOHYDRAULIC
  !--------------------------------------------------------------------
  ! Geohydraulic breaching routine
  ! - Computes seepage, critical-pipe and piping failure probabilities
  ! - Decides breach initiation stochastically (per mechanism)
  ! - Updates bed elevation (topography) if breach exists
  !--------------------------------------------------------------------
  USE BIEF
  USE DECLARATIONS_TELEMAC2D
  USE DECLARATIONS_SPECIAL
  USE INTERFACE_PARALLEL, ONLY: P_SUM, P_MAX, P_MIN
  USE BREACH_GEOHYDRAULIC_MOD
  IMPLICIT NONE

  INTEGER :: N, NSAMPLES, J, K
  REAL(dp) :: ZW, depth, randval
  REAL(dp) :: p_seepage_t, p_pipe_t, p_crit_pipe_t
  REAL(dp) :: AT1, AT2, ZB
  REAL(dp), DIMENSION(NBRECH) :: last_PROB_SEEP, last_PROB_PIPE, last_PROB_CRITPIPE

  !--------------------------------------------------------------------
  ! Initialization: ensure breach data is loaded once
  !--------------------------------------------------------------------
  IF (.NOT. DEJALU_BREACH) THEN
    CALL LECBREACH(T2D_FILES(T2DBRC)%LU)
    DEJALU_BREACH = .TRUE.
    WRITE(LU,*) 'BREACH DATA LOADED'

    DO N = 1, NBRECH
      ZCRBR%R(N) = -HUGE(100.D0)
      DO J = 1, NBNDBR%I(N)
        K = INDBR%ADR(N)%P%I(J)
        IF(ZF%R(K).GT.ZCRBR%R(N)) THEN
          ZCRBR%R(N) = ZF%R(K)
        ENDIF
      ENDDO
      IF(NCSIZE.GT.1) THEN
        ZCRBR%R(N) = P_MAX(ZCRBR%R(N))
      ENDIF
    ENDDO
  ENDIF
  !--------------------------------------------------------------------
  ! Quick exit if no breaches configured
  !--------------------------------------------------------------------
  IF (NBRECH <= 0) RETURN

  !--------------------------------------------------------------------
  ! Number of Monte Carlo samples (second dimension of seepage_front)
  !--------------------------------------------------------------------
  NSAMPLES = SIZE(seepage_front, 2)
  IF (NSAMPLES <= 0) GO TO 970

  !--------------------------------------------------------------------
  ! Main loop over potential breach locations
  !--------------------------------------------------------------------
  DO N = 1, NBRECH

    !------------------------------------------------------------
    ! If this location is NOT yet breached (DBREACH%I(N) == 0)
    ! compute probabilities and draw random tests.
    !------------------------------------------------------------
    IF (DBREACH%I(N) == 0) THEN

      ! Only options 3 or 4  support geohydraulic breaching
      IF (OPTNBR%I(N) /= 3 .AND. OPTNBR%I(N) /= 4) THEN
        WRITE(LU,30) N, OPTNBR%I(N)
        CYCLE
      END IF

      ! Compute water depth at control point (non-negative)
      IF(NUMPSD%I(N).GT.0) THEN
        ZW = ZF%R(NUMPSD%I(N)) + H%R(NUMPSD%I(N))
      ELSE
        ZW = 0.D0
      ENDIF
        !CASE WHERE ONE OF THE ENDS IS NOT IN THE SUB-DOMAIN
      IF(NCSIZE.GT.1) THEN
        ZW = P_MAX(ZW)+P_MIN(ZW)
      ENDIF
      depth = MAX(ZW - ZFINBR%R(N), 0.0_dp)

      ! Save the previous (last-step) probabilities
      last_PROB_SEEP(N)      = PROB_SEEP%R(N)
      last_PROB_CRITPIPE(N)  = PROB_CRIT_PIPE%R(N)
      last_PROB_PIPE(N)      = PROB_PIPE%R(N)

      ! --- Update current cumulative probabilities (functions in module)
      PROB_SEEP%R(N)         = compute_seepage_probability(N, NSAMPLES, depth, DT)
      PROB_CRIT_PIPE%R(N)    = compute_crit_piping_probability(N, NSAMPLES, AT)
      PROB_PIPE%R(N)         = compute_piping_probability(N, NSAMPLES, depth)

      ! Convert cumulative change into conditional (per-timestep) probabilities
      p_seepage_t   = conditional_probability(last_PROB_SEEP(N),     PROB_SEEP%R(N))
      p_crit_pipe_t = conditional_probability(last_PROB_CRITPIPE(N), PROB_CRIT_PIPE%R(N))
      p_pipe_t      = conditional_probability(last_PROB_PIPE(N),     PROB_PIPE%R(N))

      ! --- Random test for seepage-driven breach
      CALL RANDOM_NUMBER(randval)  ! uniform in [0,1)
      IF (randval < p_seepage_t) THEN
        DBREACH%I(N) = 1
        TDECBR%R(N)  = AT
        WRITE(LU,20) N, AT, PROB_SEEP%R(N)
      END IF

      ! --- Random test for critical piping-driven breach
      CALL RANDOM_NUMBER(randval)
      IF (randval < p_crit_pipe_t) THEN
        DBREACH%I(N) = 1
        TDECBR%R(N)  = AT
        WRITE(LU,21) N, AT, PROB_CRIT_PIPE%R(N)
      END IF

      ! --- Random test for (general) piping-driven breach
      CALL RANDOM_NUMBER(randval)
      IF (randval < p_pipe_t) THEN
        DBREACH%I(N) = 1
        TDECBR%R(N)  = AT
        WRITE(LU,22) N, AT, PROB_PIPE%R(N)
      END IF

    END IF  ! end of "not-yet-breached" block

    !------------------------------------------------------------
    ! If this location is breached (DBREACH%I(N) == 1), update topo
    !------------------------------------------------------------
    IF (DBREACH%I(N) == 1) THEN
      AT1 = TDECBR%R(N)
      AT2 = AT1 + DURBR%R(N)

      IF (AT1 >= 0.0_dp .AND. AT > AT1) THEN

        IF (AT > AT2) THEN
          ZB = ZFINBR%R(N)
        ELSE
          ! Linear interpolation of bed elevation during breach growth:
          ZB = ZCRBR%R(N) + (ZFINBR%R(N) - ZCRBR%R(N)) / (AT2 - AT1) * (AT - AT1)
        END IF

        ! Apply the updated bottom elevation to all nodes of the breach
        DO J = 1, NBNDBR%I(N)
          K = INDBR%ADR(N)%P%I(J)
          ZF%R(K) = MIN(ZF%R(K), ZB)
        END DO

      END IF
    END IF

  END DO  ! end NBRECH loop

  RETURN

  !--------------------------------------------------------------------
  ! Messages (structured logs)
  !--------------------------------------------------------------------
20 FORMAT(1X,'CREATION OF BREACH : ',I4,/,1X, &
          'BY SEEPAGE AT TIME : ',G16.7,/,1X, &
          'WITH A CUMULATIVE PROBABILITY : ',G16.7)

21 FORMAT(1X,'CREATION OF BREACH : ',I4,/,1X, &
          'BY CRITICAL PIPING AT TIME : ',G16.7,/,1X, &
          'WITH A CUMULATIVE PROBABILITY : ',G16.7)

22 FORMAT(1X,'CREATION OF BREACH : ',I4,/,1X, &
          'BY PIPING AT TIME : ',G16.7,/,1X, &
          'WITH A CUMULATIVE PROBABILITY : ',G16.7)

  !--------------------------------------------------------------------
  ! Error handling
  !--------------------------------------------------------------------
30 FORMAT(1X,'BREACH : ',I4,' NOT ELIGIBLE FOR GEOHYDRAULIC INITIATION',/,1X, &
          'OPTNBR  = ',I4,' (ONLY 3 OR 4 ARE VALID)')


970 CONTINUE
  WRITE(LU,*) 'BREACH_GEOHYDRAULIC ERROR: No samples for seepage probability'
  CALL PLANTE(1)
  STOP

END SUBROUTINE BREACH_GEOHYDRAULIC
