MODULE FRAGILITY_CURVES_PARAMETERS
    !! ================================================================
    !! Module: FRAGILITY_CURVES_PARAMETERS
    !!
    !! Provides:
    !!   - Definition of dike parameter type (distribution, bounds)
    !!   - Random sampling routines for Normal, LogNormal, and Constant laws
    !!   - Sampling generator constrained within user-specified bounds
    !!
    !! ================================================================
    IMPLICIT NONE
    INTEGER, PARAMETER :: dp = SELECTED_REAL_KIND(15, 307)
    REAL(dp), PARAMETER :: PI = 4.0_dp * ATAN(1.0_dp)

    TYPE :: dike_param_t
        !! Structure describing one sample parameter
        REAL(dp) :: mean    !! mean value (law-dependent interpretation)
        REAL(dp) :: sigma   !! standard deviation
        REAL(dp) :: min     !! minimum acceptable bound
        REAL(dp) :: max     !! maximum acceptable bound
        CHARACTER(LEN=5) :: pdf !! distribution type: 'norm', 'logn', 'const'
    END TYPE dike_param_t

CONTAINS

    !------------------------------------------------------------------
    !> Draw a sample from a Normal distribution using Box-Muller
    FUNCTION rand_normal(mu, sigma) RESULT(val)
        REAL(dp), INTENT(IN) :: mu, sigma
        REAL(dp) :: val, u1, u2
        CALL RANDOM_NUMBER(u1)
        CALL RANDOM_NUMBER(u2)
        val = SQRT(-2.0_dp*LOG(u1)) * COS(2.0_dp*PI*u2)
        val = mu + sigma * val
    END FUNCTION rand_normal

    !------------------------------------------------------------------
    !> Draw a sample from a LogNormal distribution
    !! @param mean_logn mean of the lognormal distribution
    !! @param std_logn  standard deviation of the lognormal distribution
    FUNCTION rand_lognormal(mean_logn, std_logn) RESULT(val)
        REAL(dp), INTENT(IN) :: mean_logn, std_logn
        REAL(dp) :: val, mu, sigma2, sigma

        ! Convert (mean, std) of lognormal to (mu, sigma) of underlying normal
        sigma2 = LOG(1.0_dp + (std_logn**2) / (mean_logn**2))
        sigma  = SQRT(sigma2)
        mu     = LOG(mean_logn) - 0.5_dp * sigma2

        val = EXP(rand_normal(mu, sigma))
    END FUNCTION rand_lognormal

    !------------------------------------------------------------------
    !> Return a constant value (degenerate distribution)
    FUNCTION rand_const(val_const) RESULT(val)
        REAL(dp), INTENT(IN) :: val_const
        REAL(dp) :: val
        val = val_const
    END FUNCTION rand_const

    !------------------------------------------------------------------
    !> Generate NSAMPLE realizations of a dike parameter
    !! Values are redrawn until they lie within [min, max].
    FUNCTION GENERATE_PARAMETERS(NSAMPLE, param) RESULT(SAMPLE_Param)
        INTEGER, INTENT(IN) :: NSAMPLE
        TYPE(dike_param_t), INTENT(IN) :: param
        REAL(dp), DIMENSION(NSAMPLE) :: SAMPLE_Param
        INTEGER :: i
        LOGICAL :: in_bounds

        DO i = 1, NSAMPLE
            in_bounds = .FALSE.
            DO WHILE (.NOT. in_bounds)
                SELECT CASE (param%pdf)
                CASE ('norm')
                    SAMPLE_Param(i) = rand_normal(param%mean, param%sigma)
                CASE ('logn')
                    SAMPLE_Param(i) = rand_lognormal(param%mean, param%sigma)
                CASE ('const')
                    SAMPLE_Param(i) = rand_const(param%mean)
                CASE DEFAULT
                    WRITE(*,*) 'ERROR in GENERATE_PARAMETERS: unknown pdf "', TRIM(param%pdf), '"'
                    STOP 1
                END SELECT

                ! Enforce bounds
                IF (SAMPLE_Param(i) >= param%min .AND. SAMPLE_Param(i) <= param%max) THEN
                    in_bounds = .TRUE.
                END IF
            END DO
        END DO
    END FUNCTION GENERATE_PARAMETERS

END MODULE FRAGILITY_CURVES_PARAMETERS
