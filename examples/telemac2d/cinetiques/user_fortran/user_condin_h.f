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
      DOUBLE PRECISION CC
      INTEGER I
!
!-----------------------------------------------------------------------
!
      CC = SQRT(4.D0*9.81D0)
!
      DO I = 1 , NPOIN
!
!       POUR TEMPS=0.9
!
!       U(I) = 2.D0*((X(I)-10.5D0)/TEMPS+C0)/3.D0
!        U(I)=MAX(0.D0,U(I))
!        H(I)=MIN(4.D0,H(I))
!        IF(X(I).GT.10.5D0+2*C0*TEMPS) THEN
!          U(I)=0.D0
!          H(I)=0.D0
!        ENDIF
!
!       POUR TEMPS=0
!
        IF(X(I).GT.10.5D0) THEN
          H%R(I) = 0.D0
!         U%R(I) = 2.D0*SQRT(9.81D0*4.D0)
        ELSE
          H%R(I) = 4.D0
        ENDIF
!
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
