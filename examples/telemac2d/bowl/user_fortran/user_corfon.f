!                    **********************
                     SUBROUTINE USER_CORFON
!                    **********************
!
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!brief    MODIFIES THE BOTTOM TOPOGRAPHY.
!
!warning  USER SUBROUTINE
!
!history  Y AUDOUIN (LNHE)
!+        20/09/2018
!+        V8P0
!+
!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC2D
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
      DOUBLE PRECISION ALPHA, RAY2,GR,PERI,PI
!
!-----------------------------------------------------------------------
!
      GR=9.81D0
      PERI=1773.D0
!     ALPHA=1.6E-7
      PI=4.D0*ATAN(1.D0)
      ALPHA=PI**2/(2.D0*PERI**2*GR)
!     ALPHA=1.6E-7
      DO I=1,NPOIN
        RAY2=X(I)**2+Y(I)**2
        ZF%R(I) = ALPHA*RAY2
      ENDDO
      RETURN
      END
