!                       *****************
                        SUBROUTINE CIRCUL
!                       *****************
!
     &(IKLE,ITEST1 ,IELEM,I1,I2,I3,X,Y,NNELMAX)
!
!***********************************************************************
!  STBTEL V5P2
!***********************************************************************
!
!brief
!+    Compute the area within the 3 points I1,I2,I3 and swap points
!+       I2 and I3 when the area is negative.
!
!history  J.C. GALLAND (LNH)
!+        16/08/89
!+        V5P2
!+   First version
!
!history  S.E.BOURBAN (EDF R&D)
!+        08/11/2022
!+        V8P4
!+   Translation of French comments into English and addition
!+     of DOXYGEN tags for automated documentation
!
!-----------------------------------------------------------------------
!| IKLE           |-->| CONNECTIVITY TABLE
!| ITEST1         |-->| INTERATOR
!| IELEM          |-->| ELEMENT NUMBER
!| I1,I2,I3       |-->| IKLE INDICES
!| X,Y            |-->| COORDINATES
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_STBTEL
      IMPLICIT NONE
!
      INTEGER, INTENT(IN) :: NNELMAX
      INTEGER, INTENT(IN) :: IELEM
      INTEGER, INTENT(INOUT) :: IKLE(NNELMAX,4)
      INTEGER, INTENT(IN) :: I1 , I2 , I3
      INTEGER, INTENT(INOUT) :: ITEST1
      DOUBLE PRECISION, INTENT(IN) :: X(*),Y(*)

      INTEGER I
!
      DOUBLE PRECISION X2 , X3 , Y2 , Y3
      DOUBLE PRECISION AIRE
!
!
      X2 = X(IKLE(IELEM,I2))-X(IKLE(IELEM,I1))
      X3 = X(IKLE(IELEM,I3))-X(IKLE(IELEM,I1))
!
      Y2 = Y(IKLE(IELEM,I2))-Y(IKLE(IELEM,I1))
      Y3 = Y(IKLE(IELEM,I3))-Y(IKLE(IELEM,I1))
!
      AIRE = X2*Y3 - X3*Y2
!
      IF (AIRE.LT.0.D0) THEN
        ITEST1 = ITEST1 + 1
        I = IKLE(IELEM,I2)
!
        IKLE(IELEM,I2) = IKLE(IELEM,I3)
        IKLE(IELEM,I3) = I
      ENDIF
!
      RETURN
      END
