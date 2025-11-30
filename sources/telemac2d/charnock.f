!> @brief CALCULATES THE DRAG COEFFICIENT USING CHARNOCKS EQUATION
!!
!! @param[in,out] FAIR           DRAG COEFFICIENT
!! @param[in]     VITV           WIND VELOCITY MAGNITUDE
!! @param[in]     ROAIR          AIR DENSITY
!! @param[in]     RHO0           WATER DENSITY
!! @param[in]     BETA_CHAR      CHARNOCK'S COEFFICIENT
!! @param[in]     GRAV           ACCELERATION DUE TO GRAVITY
!! @param[in]     KARMAN         VON KARMAN'S CONSTANT
      SUBROUTINE CHARNOCK
     &(FAIR,VITV,ROAIR,RHO0,BETA_CHAR,GRAV,KARMAN)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN) :: VITV,ROAIR,RHO0,BETA_CHAR,GRAV
      DOUBLE PRECISION, INTENT(IN) :: KARMAN
      DOUBLE PRECISION, INTENT(INOUT) :: FAIR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER NITER
      DOUBLE PRECISION TMP,TMPNEW

      ! STOP CRITERIUM
      DOUBLE PRECISION, PARAMETER :: TOL = 1.D-4
      ! ELEVATION OF THE WIND (IN PRACTICE ALWAYS 10 M)
      DOUBLE PRECISION, PARAMETER :: Z10 = 10.D0
      ! MAXIMUM NUMBER OF ITERATIONS
      DOUBLE PRECISION, PARAMETER :: MAXNITER = 100
!
!-----------------------------------------------------------------------
!  CALCULATE THE WIND DRAG
!-----------------------------------------------------------------------
!
      ! CHARNOCK'S DRAG CALCULATED USING USING NEWTON'S METHOD
      NITER = 0
      IF(VITV.GT.0.D0) THEN
        ! INITIAL GUESS (1/SQRT(CD))
        TMPNEW = 20.D0
        DO
          TMP = TMPNEW
          TMPNEW = TMP*(LOG(Z10*GRAV*TMP**2/(BETA_CHAR*VITV**2))-2.D0)
     &                /(KARMAN*TMP-2.D0)
          NITER = NITER + 1
          ! CONVERGENCE IS REACHED
          IF(ABS(TMPNEW-TMP).LT.TOL*TMP) THEN
            EXIT
          ENDIF
          IF(NITER.GE.MAXNITER) THEN
            WRITE(LU,*) 'WINDDRAG CHARNOCK: SOLUTION IS NOT CONVERGED'
            EXIT
          ENDIF
        ENDDO
        FAIR = 1.D0/(TMPNEW**2)*ROAIR/RHO0
      ELSE
        FAIR = 0.D0
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
