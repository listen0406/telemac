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
      DOUBLE PRECISION ALPHA,X1,Y1,OMEGA,RAY
      DOUBLE PRECISION R,CONST1,CONST2,GR,PERI,PI
      INTEGER I
!
!-----------------------------------------------------------------------
!
!=====================================
! DEFINITION DES PARAMETRES A UTILISER
      GR=9.81D0
      PERI=1773.D0
!     ALPHA=1.6E-7
      PI=4.D0*ATAN(1.D0)
      ALPHA=PI**2/(2.D0*PERI**2*GR)
      X1=1.0D0
      Y1=-0.41884D0
      OMEGA=SQRT(8.0D0*GR*ALPHA)
      RAY=SQRT(1.0D0/(ALPHA*(X1-Y1)))
      CONST1=1.0D0/(X1+Y1)
      CONST2=ALPHA*(Y1**2-X1**2)
! ===================================
      DO I = 1 , NPOIN
!       CALCUL DE r
        R=SQRT(X(I)**2+Y(I)**2)
        IF(R.LE.RAY) THEN
          H%R(I) = CONST1+(CONST2*R**2)*CONST1**2
        ELSE
          H%R(I) = 0.D0
        ENDIF
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
