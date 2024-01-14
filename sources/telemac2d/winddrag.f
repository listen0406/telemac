!                   *****************
                    SUBROUTINE WINDDRAG
!                   *****************
!
     &(FAIR,FAIRACCU,VITV,RHO0,BETA_CHAR,GRAV, KARMAN)
!
!***********************************************************************
! TELEMAC2D   V8P5
!***********************************************************************
!
!brief    Calculates the wind drag coefficients

!
!history  W.A. Breugem & Kai Chu
!+        12/01/2024
!+        V8P5
!

!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| AT             |-->| TIME

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: FAIRACCU
      DOUBLE PRECISION, INTENT(IN) :: VITV,RHO0,BETA_CHAR,GRAV, KARMAN
      DOUBLE PRECISION, INTENT(INOUT) :: FAIR

!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: NITER
      DOUBLE PRECISION :: TMP, TMPNEW

      !Air density
      DOUBLE PRECISION, PARAMETER :: ROAIR = 1.3D0
      ! Stop criterium for
      DOUBLE PRECISION, PARAMETER :: TOL = 1.0D-4
      ! Elevation of the wind (in practioce always 10 m)
      DOUBLE PRECISION, PARAMETER :: Z10 = 10.0D0
      ! Maximum number of iterations
      DOUBLE PRECISION, PARAMETER :: MAXNITER = 100
!
!-----------------------------------------------------------------------
!  Calculate the wind drag
!-----------------------------------------------------------------------
!
      SELECT CASE (FAIRACCU)
        CASE (0)
          ! constant wind drag
          ! nothing to do
        CASE (1)
          ! Flather's method
            IF(VITV.LE.5.D0) THEN
              FAIR = ROAIR/RHO0*0.565D-3
            ELSEIF (VITV.LE.19.22D0) THEN
              FAIR = ROAIR/RHO0*(-0.12D0+0.137D0*VITV)*1.D-3
            ELSE
              FAIR = ROAIR/RHO0*2.513D-3
            ENDIF
        CASE (2)
          ! Charnock's method
            NITER = 0
            IF (VITV.GT.0.0D0) THEN
              ! initial guess (1/sqrt(cd))
              TMPNEW = 20.D0
              DO WHILE (.TRUE.)
                TMP = TMPNEW
                TMPNEW = TMP*
     &           (LOG(Z10*GRAV*TMP**2/(BETA_CHAR*VITV**2))-2.D0)/
     &           (KARMAN*TMP-2.D0)
                NITER = NITER + 1
                !Convergence is reached
                IF (ABS(TMPNEW-TMP).LT. TOL*TMP) THEN
                  EXIT
                ENDIF
                IF (NITER .GE. MAXNITER) THEN
                  WRITE (LU,*)
     &           'WINDDRAG CHARNOCK: SOLUTION DID NOT CONVERGE'
                  EXIT
                ENDIF
              ENDDO
              FAIR = 1.D0/(TMPNEW**2)*ROAIR/RHO0
            ELSE
              FAIR = 0.0D0
            ENDIF
        CASE (3)
          !Simplified Charnock method
        CASE DEFAULT
          WRITE (LU,*) 'WRONG VALUE SPECIFIED FOR FAIRACCU ',
     &      FAIRACCU, 'ALLOWED ARE 0 TO 3'
          CALL PLANTE(1)
      END SELECT

      RETURN
      END
