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
!
!-----------------------------------------------------------------------
!
      DO I=1,NPOIN
        IF(X(I).GT.417939.D0.AND.X(I).LT.421750.D0.AND.
     &       Y(I).GT.283000.D0.AND.Y(I).LT.284451.D0      ) THEN
          ZF%R(I)=0.D0
        ENDIF
        IF(X(I).GT.410500.D0.AND.X(I).LT.411750.D0.AND.
     &       Y(I).GT.255750.D0.AND.Y(I).LT.256250.D0      ) THEN
          ZF%R(I)=0.D0
        ENDIF
      ENDDO
      RETURN
      END
