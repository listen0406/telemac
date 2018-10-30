!                    **********************
                     SUBROUTINE USER_STRCHE
!                    **********************
!
!
!***********************************************************************
! BIEF
!***********************************************************************
!
!brief    COMPUTES THE BOTTOM FRICTION COEFFICIENT
!+                IF VARIABLE IN SPACE.
!
!note     IN PARAMETER ESTIMATION WITH A LIST OF TESTS,
!+         THESE VALUES ARE DISCARDED.
!
!warning  USER SUBROUTINE; MUST BE CODED BY THE USER; THIS IS MERELY AN EXAMPLE
!code
!+  HERE A CONSTANT FRICTION VALUE IS GIVEN:
!+
!+  DO I=1,NPOIN
!+    CHESTR%R(I) = 60.D0
!+  ENDDO
!
!history  J-M HERVOUET (LNH)
!+        01/10/96
!+        V5P2
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
!
!     DECLARATIONS MUST BE ADAPTED TO EVERY CODE
!     THIS EXAMPLE APPLIES TO TELEMAC2D
!
      USE DECLARATIONS_TELEMAC2D
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
!
!-----------------------------------------------------------------------
!
      DO I=1,NPOIN
        IF (Y(I)-X(I).GE.10000.D0) THEN
          CHESTR%R(I) = 70.D0
        ELSEIF (X(I).LE.370000.D0) THEN
          CHESTR%R(I) = 75.D0
        ELSEIF (X(I).LE.374000.D0.AND.Y(I).GE.282000.D0) THEN
          CHESTR%R(I) = 70.D0
        ELSE
          CHESTR%R(I) = 60.D0
        ENDIF
      ENDDO
!
!-----------------------------------------------------------------------
!
      WRITE(LU,*) 'STRCHE (BIEF): MODIFICATION OF FRICTION'
      WRITE(LU,*)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
