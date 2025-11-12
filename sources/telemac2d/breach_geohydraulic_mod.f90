MODULE BREACH_GEOHYDRAULIC_MOD
  !==================================================================
  ! Module: BREACH_GEOHYDRAULIC_MOD
  ! Purpose: Fast geohydraulic breach probability computations
  !==================================================================

  USE BIEF
  USE DECLARATIONS_TELEMAC2D
  IMPLICIT NONE

  INTEGER, PARAMETER :: dp = SELECTED_REAL_KIND(15, 307)

CONTAINS
  !==================================================================
  FUNCTION compute_seepage_probability(N, NSAMPLES, depth, DT) RESULT(prob)
    !----------------------------------------------------------------
    ! Compute seepage failure probability
    ! Based on Vorogushyn (2009), Eq.11
    !----------------------------------------------------------------
    INTEGER, INTENT(IN) :: N, NSAMPLES
    REAL(dp), INTENT(IN) :: depth, DT
    REAL(dp) :: prob

    REAL(dp), DIMENSION(NSAMPLES) :: hp, kappa, incr
    REAL(dp), DIMENSION(NSAMPLES) :: sf_old, sf_new
    REAL(dp), DIMENSION(NSAMPLES) :: f_len

    ! Preload arrays for cache efficiency
    hp = depth + thickness_clay_layer(N,1:NSAMPLES) + &
         0.5_dp * thickness_sand_layer(N,1:NSAMPLES)

    kappa = 2.0_dp * hydraulic_conductivity_dike_material(N,1:NSAMPLES) / &
            air_filled_porosity(N,1:NSAMPLES)

    incr = kappa * hp * DT

    sf_old = seepage_front(N,1:NSAMPLES)
    sf_new = SQRT(sf_old*sf_old + incr)
    !TO DO USE INT OF DEPTH
    seepage_front(N,1:NSAMPLES) = sf_new

    f_len = dike_foundation_length(N,1:NSAMPLES)
    prob  = REAL(COUNT(f_len < sf_new), dp) / REAL(NSAMPLES, dp)
    IF (DEBUG > 0) WRITE(LU,*) 'SEEPAGE PROB N=', N, ' prob=', prob
  END FUNCTION compute_seepage_probability

  !==================================================================
  FUNCTION compute_crit_pipe_probability(N, NSAMPLES, AT) RESULT(prob)
    !----------------------------------------------------------------
    ! Compute critical pipe probability (Vorogushyn 2009, Eq.26)
    !----------------------------------------------------------------
    INTEGER, INTENT(IN) :: N, NSAMPLES
    REAL(dp), INTENT(IN) :: AT
    REAL(dp) :: prob
    REAL(dp), DIMENSION(NSAMPLES) :: pipe_length, f_len

    pipe_length = velocity_of_pipe_development(N,1:NSAMPLES) * &
                  AT / 86400.0_dp  ! sec -> days

    f_len = dike_foundation_length(N,1:NSAMPLES)
    prob  = REAL(COUNT(f_len < pipe_length), dp) / REAL(NSAMPLES, dp)

    IF (DEBUG > 0) WRITE(LU,*) 'CRIT_PIPE PROB N=', N, ' prob=', prob
  END FUNCTION compute_crit_pipe_probability

  !==================================================================
  FUNCTION compute_piping_probability(N, NSAMPLES, depth) RESULT(prob)
    !----------------------------------------------------------------
    ! Compute general piping instability probability
    ! Vorogushyn (2009), Eq.22–24
    !----------------------------------------------------------------
    INTEGER, INTENT(IN) :: N, NSAMPLES
    REAL(dp), INTENT(IN) :: depth
    REAL(dp) :: prob
    REAL(dp), PARAMETER :: kin_visc = 1.004e-6_dp, g_w = 9.810_dp
    REAL(dp), PARAMETER :: PI = 4.0_dp*ATAN(1.0_dp)

    REAL(dp), DIMENSION(NSAMPLES) :: kappa, beta, alpha, crit_load
    REAL(dp), DIMENSION(NSAMPLES) :: f_len, d_sand, w_sand, phi

    kappa = kin_visc / GRAV * hydraulic_conductivity_dike_foundation(N,1:NSAMPLES)
    f_len = dike_foundation_length(N,1:NSAMPLES)
    d_sand = thickness_sand_layer(N,1:NSAMPLES)
    w_sand = weight_per_volume_of_sand(N,1:NSAMPLES)
    phi    = friction_angle(N,1:NSAMPLES)

    ! Empirical beta coefficient
    beta = white_coefficient(N,1:NSAMPLES) * &
           ((particle_diameter(N,1:NSAMPLES)**2 / kappa) * &
            (particle_diameter(N,1:NSAMPLES) / f_len))**(1.0_dp/3.0_dp)

    ! Alpha factor (simplified for speed)
    alpha = (d_sand / f_len)**(0.28_dp / ((d_sand / f_len)**2.8_dp - 1.0_dp))

    ! Critical hydraulic load
    crit_load = alpha * beta * ((w_sand / g_w) - 1.0_dp) * &
                TAN(phi * PI / 180.0_dp) * (0.68_dp - 0.1_dp * LOG(beta)) * f_len

    prob = REAL(COUNT(crit_load < depth), dp) / REAL(NSAMPLES, dp)

    IF (DEBUG > 0) WRITE(LU,*) 'PIPING PROB N=', N, ' prob=', prob
  END FUNCTION compute_piping_probability

  !==================================================================
  FUNCTION compute_rupture_probability(N, NSAMPLES, depth) RESULT(prob)
    !----------------------------------------------------------------
    ! Compute clay layer rupture probability (Eq.15)
    !----------------------------------------------------------------
    INTEGER, INTENT(IN) :: N, NSAMPLES
    REAL(dp), INTENT(IN) :: depth
    REAL(dp) :: prob
    REAL(dp), PARAMETER :: g_w = 9.810_dp
    REAL(dp), DIMENSION(NSAMPLES) :: crit_load

    crit_load = (weight_per_volume_of_clay(N,1:NSAMPLES) / g_w) * &
                thickness_clay_layer(N,1:NSAMPLES)

    prob = REAL(COUNT(crit_load < depth), dp) / REAL(NSAMPLES, dp)

    IF (DEBUG > 0) WRITE(LU,*) 'RUPTURE PROB N=', N, ' prob=', prob
  END FUNCTION compute_rupture_probability

  !==================================================================
  FUNCTION compute_seepage_core_probability(N, NSAMPLES, depth) RESULT(prob)
    !----------------------------------------------------------------
    ! Compute seepage core probability (Eq.30)
    !----------------------------------------------------------------
    INTEGER, INTENT(IN) :: N, NSAMPLES
    REAL(dp), INTENT(IN) :: depth
    REAL(dp) :: prob, ht
    REAL(dp), DIMENSION(NSAMPLES) :: kappa, sf_new, f_len

    kappa = 2.0_dp * hydraulic_conductivity_dike_material(N,1:NSAMPLES) / &
            air_filled_porosity(N,1:NSAMPLES)

    ht = int_depth%R(N) / time_breach%R(N)

    sf_new = SQRT(MAX(0.0_dp, kappa * int_depth%R(N) - 0.25_dp * ht**2)) + &
             0.5_dp * ht * inner_slope(N,1:NSAMPLES)

    f_len = dike_foundation_length(N,1:NSAMPLES)
    prob  = REAL(COUNT(f_len < sf_new), dp) / REAL(NSAMPLES, dp)

    IF (DEBUG > 0) WRITE(LU,*) 'SEEPAGE CORE PROB N=', N, ' prob=', prob
  END FUNCTION compute_seepage_core_probability

  !==================================================================
  FUNCTION conditional_probability(prev, current) RESULT(p_t)
    !----------------------------------------------------------------
    ! Compute conditional timestep probability increment
    !----------------------------------------------------------------
    REAL(dp), INTENT(IN) :: prev, current
    REAL(dp) :: p_t

    IF (prev >= 1.0_dp - 1.0E-12_dp) THEN
      p_t = 1.0_dp
    ELSE
      p_t = 1.0_dp - (1.0_dp - current) / (1.0_dp - prev)
      p_t = MAX(0.0_dp, MIN(1.0_dp, p_t))
    END IF

    IF (DEBUG > 0) WRITE(LU,*) 'COND PROB prev=', prev, ' curr=', current, &
                               ' p_t=', p_t
  END FUNCTION conditional_probability

  !==================================================================
  SUBROUTINE test_breach(N, p_t, p_cum, mechanism, AT)
    !----------------------------------------------------------------
    ! Test stochastic breach triggering for a given failure mechanism
    !----------------------------------------------------------------
    INTEGER, INTENT(IN) :: N        ! Breach index
    REAL(dp), INTENT(IN) :: p_t     ! Conditional probability
    REAL(dp), INTENT(IN) :: p_cum   ! Cumulative probability
    REAL(dp), INTENT(IN) :: AT      ! Current simulation time
    CHARACTER(LEN=*), INTENT(IN) :: mechanism
    REAL(dp) :: r                   ! Random number

    IF (p_t <= 0.0_dp) RETURN

    CALL RANDOM_NUMBER(r)

    IF (r < p_t) THEN
      DBREACH%I(N) = 1
      TDECBR%R(N)  = AT
      WRITE(LU, '(1X,"BREACH ",I4," BY ",A," AT ",G16.7, &
                 " (CUM. PROB=",G16.7,")")') &
           N, TRIM(mechanism), AT, p_cum
    END IF

  END SUBROUTINE test_breach



END MODULE BREACH_GEOHYDRAULIC_MOD
