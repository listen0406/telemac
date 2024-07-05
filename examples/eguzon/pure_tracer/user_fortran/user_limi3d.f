!                   **********************
                    SUBROUTINE USER_LIMI3D
!                   **********************
!
!
!***********************************************************************
! TELEMAC3D
!***********************************************************************
!
!brief    INITIALISES TYPES OF 3D BOUNDARY CONDITIONS.
!+
!+            SETS THE VALUE OF SOME COEFFICIENTS.
!
!history  JACEK A. JANKOWSKI PINXIT
!+        **/03/99
!+
!+   FORTRAN95 VERSION
!
!history  Y. AUDOUIN (LNHE)
!+        22/10/18
!+        V8P1
!+   Creation from LIMI3D
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC3D
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
      INTEGER IPOIN2, IPLAN, IPTFR, IPTFR3, ITRAC
!
!-----------------------------------------------------------------------
!
!     **************
!     TRACERS BC'S
!     **************
!
!     BOTTOM : HOMOGENOUS DIRICHLET 
!     ======
!
      IF (NTRAC.NE.0) THEN
         DO ITRAC = 1,NTRAC
            DO IPOIN2 = 1,NPOIN2
               LITABF%ADR(ITRAC)%P%I(IPOIN2) = KENT !CHOIX : KLOG, KADH, KSORT, KENT
               TABORF%ADR(ITRAC)%P%R(IPOIN2) = 0.D0
!              ATABOF%ADR(ITRAC)%P%R(IPOIN2) = 0.D0
!              BTABOF%ADR(ITRAC)%P%R(IPOIN2) = 0.D0
            ENDDO
!           ATABOF%ADR(ITRAC)%P%TYPR='0'
!           BTABOF%ADR(ITRAC)%P%TYPR='0'
!
!
!     FREE SURFACE : HOMOGENOUS DIRICHLET
!     ============
!
!     DEFAULT: NEUMANN BC'S
!
            DO IPOIN2 = 1,NPOIN2
               LITABS%ADR(ITRAC)%P%I(IPOIN2) = KENT !CHOIX : KLOG, KADH, KSORT, KENT
               TABORS%ADR(ITRAC)%P%R(IPOIN2) = 0.D0
!              ATABOS%ADR(ITRAC)%P%R(IPOIN2) = 0.D0
!              BTABOS%ADR(ITRAC)%P%R(IPOIN2) = 0.D0
          ENDDO
!          ATABOS%ADR(ITRAC)%P%TYPR='0'
!          BTABOS%ADR(ITRAC)%P%TYPR='0'
!
        ENDDO
      ENDIF
!
!-----------------------------------------------------------------------
!
!
!-----------------------------------------------------------------------
!
      RETURN
      END
