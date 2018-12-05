!                    ********************************
                     SUBROUTINE USER_PRERES_TELEMAC2D
!                    ********************************
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!brief    PREPARES THE USER VARIABLES WHICH WILL BE WRITTEN TO
!+                THE RESULTS FILE OR TO THE LISTING.
!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC2D
      USE INTERFACE_TELEMAC2D, EX_USER_PRERES_TELEMAC2D
     &                         => USER_PRERES_TELEMAC2D

!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL, ONLY : P_DMAX,P_DMIN
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION H00, R, A, L
      DOUBLE PRECISION ETA, OMEGA, GR
      INTEGER I
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IF((SORLEO(23).OR.SORIMP(23))) THEN
        H00 = 0.1D0
        A  = 1.0D0
        L  = 4.0D0
        GR = 9.81D0  !Gravity acceleration
        OMEGA = SQRT(2*GR*H00)/A
        ETA = 0.5

!
        DO I = 1 , NPOIN
          R=SQRT((X(I)-L/2.)**2 + (Y(I)-L/2.)**2)
!
          ! Wather depth
          PRIVE1(I) = MAX(
     &        (ETA*H00/A**2)*(2*(X(I)-L/2.)*COS(OMEGA*AT) +
     &           2*(Y(I)-L/2.)*SIN(OMEGA*AT) -
     &                    ETA ) - ZF%R(I), 0.D0)
!
          ! Velocity u
          PRIVE2(I) = -ETA*OMEGA*SIN(OMEGA*AT)
!
          ! Velocity v
          PRIVE3(I) = ETA*OMEGA*COS(OMEGA*AT)
        ENDDO
      ENDIF
!
!=======================================================================
!
      RETURN
      END
