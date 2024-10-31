!                   **********************
                    SUBROUTINE USER_BORD3D
!                   **********************
!
!
!***********************************************************************
! TELEMAC3D   V7P3
!***********************************************************************
!
!brief    SPECIFIC BOUNDARY CONDITIONS NOT IMPLEMENTED IN USUAL BORD3D.
!
!warning  MAY BE MODIFIED BY THE USER
!
!history  C.-T. PHAM (LNHE)
!+        04/04/2017
!+        V7P3
!+   Creation from BORD3D and 4 examples of TELEMAC-3D:
!+   stratification, tetra, NonLinearWave and Viollet
!+   Prescribed stratification over the vertical along a liquid boundary
!+   for stratification and tetra cases
!+   Specific boundary conditions for H, U, V and P for lateral
!+   boundaries for NonLinearWave case
!+   Specific boundary conditions for U, V, temp, epsilon for Viollet
!+
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC3D
!      USE INTERFACE_TELEMAC3D
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!-----------------------------------------------------------------------
!
      INTEGER IPTFR2,IPOIN2
      DOUBLE PRECISION ETA,C
      !tidal period of two hours
      DOUBLE PRECISION, PARAMETER :: OMEGA=8.726646259971648D-4
      !water depth at the boundary
      DOUBLE PRECISION, PARAMETER :: HOBC =10.0D0
      !water level amplitude
      DOUBLE PRECISION, PARAMETER :: ETAHAT=1.0D0
    
!
!-----------------------------------------------------------------------
!

      !Prescribe the water level at the offsure boundary according to a proagating tidal wave
      C = SQRT(GRAV*HOBC)
      DO IPTFR2=1,NPTFR2
        IF (LIHBOR%I(IPTFR2).EQ.KENT) THEN
          IPOIN2 = NBOR2%I(IPTFR2)
          ETA   = ETAHAT*SIN(OMEGA*(AT+MESH2D%X%R(IPOIN2)/C))
          HBOR%R(IPTFR2) = ETA-Z(IPOIN2)
        ENDIF
      ENDDO

!
!-----------------------------------------------------------------------
!
      RETURN
      END
