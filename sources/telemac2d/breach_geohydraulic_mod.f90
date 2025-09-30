MODULE BREACH_GEOHYDRAULIC_MOD
  !====================================================================
  ! Module containing geohydraulic breach probability functions.
  ! Provides:
  !   - Seepage failure probability
  !   - Critical piping probability
  !   - General piping probability
  !   - Conditional timestep probability
  !====================================================================

  USE BIEF
  USE DECLARATIONS_TELEMAC2D
  IMPLICIT NONE

  INTEGER, PARAMETER :: dp = SELECTED_REAL_KIND(15, 307)

CONTAINS

  !====================================================================
  ! Function: compute_seepage_probability
  ! Purpose : Compute probability of seepage exceeding foundation length
  ! Arguments:
  !   N        : breach index
  !   NSAMPLES : number of Monte Carlo samples
  !   depth    : hydraulic head (water depth above base)
  !   DT       : timestep length
  ! Returns:
  !   prob     : fraction of samples exceeding foundation
  !====================================================================
  FUNCTION compute_seepage_probability(N, NSAMPLES, depth, DT) RESULT(prob)
    INTEGER, INTENT(IN) :: N, NSAMPLES
    REAL(dp), INTENT(IN) :: depth, DT
    REAL(dp) :: prob
    REAL(dp), DIMENSION(NSAMPLES) :: hp, kappa, incr

    !--- Effective hydraulic head for each sample
    hp = depth + thickness_clay_layer(N,1:NSAMPLES) + 0.5_dp*thickness_sand_layer(N,1:NSAMPLES)

    !--- Hydraulic conductivity per porosity
    kappa = 2.0_dp * hydraulic_conductivity_dike_material(N,1:NSAMPLES) / &
            air_filled_porosity(N,1:NSAMPLES)

    !--- Increment seepage front length
    incr = (kappa**2) * hp * DT
    seepage_front(N,1:NSAMPLES) = SQRT(seepage_front(N,1:NSAMPLES)**2 + incr)

    !--- Probability = fraction of samples exceeding foundation length
    prob = REAL(COUNT(dike_foundation_length(N,1:NSAMPLES) < seepage_front(N,1:NSAMPLES)), dp) &
           / REAL(NSAMPLES, dp)
  END FUNCTION compute_seepage_probability

  !====================================================================
  ! Function: compute_crit_piping_probability
  ! Purpose : Compute probability of critical pipe formation
  ! Arguments:
  !   N        : breach index
  !   NSAMPLES : number of Monte Carlo samples
  !   AT       : current simulation time
  ! Returns:
  !   prob     : fraction of samples exceeding critical pipe length
  !====================================================================
  FUNCTION compute_crit_piping_probability(N, NSAMPLES, AT) RESULT(prob)
    INTEGER, INTENT(IN) :: N, NSAMPLES
    REAL(dp), INTENT(IN) :: AT
    REAL(dp) :: prob
    REAL(dp), DIMENSION(NSAMPLES) :: pipe_length
    LOGICAL, DIMENSION(NSAMPLES) :: failed

    !--- Compute pipe length for each sample
    pipe_length = velocity_of_pipe_development(N,1:NSAMPLES) / (60.0_dp*60.0_dp*24.0_dp) * AT

    !--- Compare against foundation length
    failed = dike_foundation_length(N,1:NSAMPLES) < pipe_length

    !--- Probability = fraction of failed samples
    prob = REAL(COUNT(failed), dp) / REAL(NSAMPLES, dp)
  END FUNCTION compute_crit_piping_probability

  !====================================================================
  ! Function: compute_piping_probability
  ! Purpose : Compute probability of general piping instability
  ! Arguments:
  !   N        : breach index
  !   NSAMPLES : number of Monte Carlo samples
  !   depth    : hydraulic head (water depth above base)
  ! Returns:
  !   prob     : fraction of samples exceeding critical hydraulic load
  !====================================================================
  FUNCTION compute_piping_probability(N, NSAMPLES, depth) RESULT(prob)
    INTEGER, INTENT(IN) :: N, NSAMPLES
    REAL(dp), INTENT(IN) :: depth
    REAL(dp), PARAMETER :: kinetic_viscosity = 1.004e-6_dp
    REAL(dp), PARAMETER :: gamma_water = 9.810_dp
    REAL(dp), PARAMETER :: PI = 4.0_dp * ATAN(1.0_dp)
    REAL(dp) :: prob

    REAL(dp), DIMENSION(NSAMPLES) :: kappa, beta, alpha, critical_load
    LOGICAL, DIMENSION(NSAMPLES) :: failed

    kappa = kinetic_viscosity / GRAV * hydraulic_conductivity_dike_foundation(N,1:NSAMPLES)

    beta = white_coefficient(N,1:NSAMPLES) * ((particle_diameter(N,1:NSAMPLES)**2 / kappa) * &
           (particle_diameter(N,1:NSAMPLES) / dike_foundation_length(N,1:NSAMPLES)))**(1.0_dp/3.0_dp)

    alpha = (thickness_sand_layer(N,1:NSAMPLES) / dike_foundation_length(N,1:NSAMPLES))** &
            (0.28_dp / ((thickness_sand_layer(N,1:NSAMPLES) / dike_foundation_length(N,1:NSAMPLES))**2.8_dp - 1.0_dp))

    !--- Critical hydraulic load for piping
    critical_load = alpha * beta * ((weight_per_volume_of_sand(N,1:NSAMPLES)/gamma_water) - 1.0_dp) * &
                    TAN(friction_angle(N,1:NSAMPLES) * PI / 180.0_dp) * &
                    (0.68_dp - 0.1_dp*LOG(beta)) * dike_foundation_length(N,1:NSAMPLES)

    !--- Compare critical load with hydraulic head
    failed = critical_load < depth

    !--- Probability = fraction of failed samples
    prob = REAL(COUNT(failed), dp) / REAL(NSAMPLES, dp)
  END FUNCTION compute_piping_probability

  !====================================================================
  ! Function: conditional_probability
  ! Purpose : Compute per-timestep conditional probability increment
  ! Arguments:
  !   prev    : probability at previous timestep
  !   current : cumulative probability at current timestep
  ! Returns:
  !   p_t     : conditional probability for this timestep
  !====================================================================
  FUNCTION conditional_probability(prev, current) RESULT(p_t)
    REAL(dp), INTENT(IN) :: prev, current
    REAL(dp) :: p_t

    IF (prev >= 1.0_dp - 1.0E-12_dp) THEN
      p_t = 1.0_dp
    ELSE
      p_t = 1.0_dp - (1.0_dp - current) / (1.0_dp - prev)
      p_t = MAX(0.0_dp, MIN(1.0_dp, p_t))
    END IF
  END FUNCTION conditional_probability

END MODULE BREACH_GEOHYDRAULIC_MOD
