!                    ************************
                     SUBROUTINE USER_CONDIN_H
!                    ************************
!
!
!***********************************************************************
! TELEMAC2D   V7P3
!***********************************************************************
!
!brief    USER INITIALISES THE PHYSICAL PARAMETERS U, V
!
!history  J-M HERVOUET (LNHE)
!+        30/08/2007
!+        V6P0
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC2D
      USE TPXO
      USE OKADA
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
      DOUBLE PRECISION G
      DOUBLE PRECISION H00, H20, Q0
      DOUBLE PRECISION FR0, FR20
!
!-----------------------------------------------------------------------
!
      G = 9.81D0
      Q0 = 2.D0
      FR0 = 1.5D0
      FR20 = 0.5D0
!
      H00 = (Q0**2/G/FR0**2)**(1.D0/3.D0)
      H20 = (Q0**2/G/FR20**2)**(1.D0/3.D0)
!
      DO I = 1,NPOIN
        H%R(I) = H00 + (H20-H00)*X(I)/20.D0
        U%R(I) = Q0/H%R(I)
        V%R(I) = 0.D0
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
