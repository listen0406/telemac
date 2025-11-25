SUBROUTINE BREACH_GEOHYDRAULIC
!------------------------------------------------------------------ 
! Geohydraulic breaching routine 
! - Compute seepage (fundation and core), critical-pipe, 
!   rupture and piping failure probabilities 
! - Decide breach initiation stochastically 
! - Update bed elevation (topography) when breach exists 
!------------------------------------------------------------------
  USE BIEF
  USE DECLARATIONS_TELEMAC2D
  USE DECLARATIONS_SPECIAL
  USE INTERFACE_PARALLEL, ONLY: P_SUM, P_MAX, P_MIN
  USE BREACH_GEOHYDRAULIC_MOD
  IMPLICIT NONE

  !==================================================================
  ! Local variables
  !==================================================================
  INTEGER :: N, NSAMPLES, J, K
  INTEGER :: CURNBR

  REAL(dp) :: ZW, depth, randval, AT1, AT2, ZB
  REAL(dp) :: p_seepage_t, p_pipe_t, p_crit_pipe_t
  REAL(dp) :: p_rupture_t, p_seepage_core_t

  INTEGER,  DIMENSION(NPOIN) :: TEMPND
  REAL(dp), DIMENSION(NBRECH) :: last_PROB_SEEP, last_PROB_PIPE
  REAL(dp), DIMENSION(NBRECH) :: last_PROB_CRIT_PIPE, last_PROB_RUPTURE
  REAL(dp), DIMENSION(NBRECH) :: last_PROB_SEEP_CORE

  CHARACTER(LEN=30) :: mech_name
  REAL(dp) :: prob_t, prob_cum

  !==================================================================
  ! Step 1. Initialization (read data only once)
  !==================================================================
  IF (.NOT. DEJALU_BREACH) THEN
    CALL LECBREACH(T2D_FILES(T2DBRC)%LU)
    DEJALU_BREACH = .TRUE.
    IF (DEBUG.GT.0) WRITE(LU,*) 'BREACH DATA LOADED'

    DO N = 1, NBRECH
      ZCRBR%R(N) = -HUGE(1.0_dp)
      DO J = 1, NBNDBR%I(N)
        K = INDBR%ADR(N)%P%I(J)
        ZCRBR%R(N) = MAX(ZCRBR%R(N), ZF%R(K))
      END DO
      IF (NCSIZE.GT.1) ZCRBR%R(N) = P_MAX(ZCRBR%R(N))
    END DO
  END IF

  !==================================================================
  ! Step 2. Sanity checks
  !==================================================================
  IF (NBRECH <= 0) RETURN
  NSAMPLES = SIZE(seepage_front, 2)
  IF (NSAMPLES <= 0) THEN
    WRITE(LU, 31)
    CALL PLANTE(1)
    STOP
  END IF

  !==================================================================
  ! Step 3. Loop over all breach locations
  !==================================================================
  DO N = 1, NBRECH

    !--------------------------------------------------------------
    ! Skip non-eligible locations
    !--------------------------------------------------------------
    IF (OPTNBR%I(N) /= 3 .AND. OPTNBR%I(N) /= 4) THEN
      WRITE(LU,30) N, OPTNBR%I(N)
      CYCLE
    END IF

    !--------------------------------------------------------------
    ! Compute hydraulic head at control point
    !--------------------------------------------------------------
    IF (NUMPSD%I(N) > 0) THEN
      ZW = ZF%R(NUMPSD%I(N)) + H%R(NUMPSD%I(N))
    ELSE
      ZW = 0.0_dp
    END IF
    IF (NCSIZE.GT.1) ZW = P_MAX(ZW) + P_MIN(ZW)

    depth = MAX(ZW - ZFINBR%R(N), 0.0_dp)

    IF (depth <= 0.0_dp) CYCLE

    !--------------------------------------------------------------
    ! Non-breached case -> update probabilities
    !--------------------------------------------------------------
    IF (DBREACH%I(N) == 0) THEN

      ! Update integrated depth and breach time
      int_depth%R(N) = int_depth%R(N) + depth*DT
      time_breach%R(N) = time_breach%R(N) + DT

      ! Backup old cumulative probabilities
      last_PROB_SEEP(N)       = PROB_SEEP%R(N)
      last_PROB_CRIT_PIPE(N)  = PROB_CRIT_PIPE%R(N)
      last_PROB_PIPE(N)       = PROB_PIPE%R(N)
      last_PROB_RUPTURE(N)    = PROB_RUPTURE%R(N)
      last_PROB_SEEP_CORE(N)  = PROB_SEEP_CORE%R(N)

      ! Compute new cumulative probabilities
      PROB_SEEP%R(N) = compute_seepage_probability( &
                         N, NSAMPLES, depth, DT )
      PROB_CRIT_PIPE%R(N) = compute_crit_pipe_probability( &
                         N, NSAMPLES, AT )
      PROB_PIPE%R(N) = compute_piping_probability( &
                         N, NSAMPLES, depth )
      PROB_RUPTURE%R(N) = compute_rupture_probability( &
                         N, NSAMPLES, depth )
      PROB_SEEP_CORE%R(N) = compute_seepage_core_probability( &
                         N, NSAMPLES, depth )


      ! Convert to per-timestep (conditional) probabilities
      p_seepage_t = conditional_probability( &
                      last_PROB_SEEP(N), PROB_SEEP%R(N) )
      p_crit_pipe_t = conditional_probability( &
                      last_PROB_CRIT_PIPE(N), PROB_CRIT_PIPE%R(N) )
      p_pipe_t = conditional_probability( &
                      last_PROB_PIPE(N), PROB_PIPE%R(N) )
      p_rupture_t = conditional_probability( &
                      last_PROB_RUPTURE(N), PROB_RUPTURE%R(N) )
      p_seepage_core_t = conditional_probability( &
                      last_PROB_SEEP_CORE(N), PROB_SEEP_CORE%R(N) )


      !------------------------------------------------------------
      ! Perform stochastic breach triggering for all mechanisms
      !------------------------------------------------------------
      CALL test_breach( N, p_seepage_t, PROB_SEEP%R(N), 'SEEPAGE', AT )
      CALL test_breach( N, p_crit_pipe_t, PROB_CRIT_PIPE%R(N), &
                        'CRITICAL PIPING', AT )
      CALL test_breach( N, p_pipe_t, PROB_PIPE%R(N), 'PIPING', AT )
      CALL test_breach( N, p_rupture_t, PROB_RUPTURE%R(N), 'RUPTURE', AT )
      CALL test_breach( N, p_seepage_core_t, PROB_SEEP_CORE%R(N), &
                        'SEEPAGE CORE', AT )
    END IF  ! not breached yet

    !--------------------------------------------------------------
    ! Breached case -> update topography
    !--------------------------------------------------------------
    CURNBR = NBNDBR%I(N)
    DO J = 1, CURNBR
      TEMPND(J) = INDBR%ADR(J)%P%I(J)
    END DO
    IF (DBREACH%I(N) == 1) CALL BREACH_DEVELOPMENT(N,CURNBR,TEMPND)
  END DO ! NBRECH

  RETURN

  !==================================================================
  ! Formats
  !==================================================================
30 FORMAT(1X,'BREACH ',I4,' NOT ELIGIBLE FOR GEOHYDRAULIC INITIATION',/,1X, &
          'OPTNBR = ',I4,' (ONLY 3 OR 4 ARE VALID)')
  
31 FORMAT(1X, 'GEOHYDRAULIC BREACH: NO SAMPLES FOUND - STOPPING')
END SUBROUTINE BREACH_GEOHYDRAULIC