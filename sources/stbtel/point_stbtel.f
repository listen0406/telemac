!                     ***********************
                      SUBROUTINE POINT_STBTEL
!                     ***********************
!
!***********************************************************************
!   STBTEL V5P1
!***********************************************************************
!
!brief    Use to building array pointers and larger array A and IA
!+        Dynamic memory allocation changed it all to just sizing.
!
!history  J.C. GALLAND (LNH)
!+        09/08/89
!+        V5P2
!+   Creation of the subroutine.
!
!history  J-M JANIN (LNH)
!+        19/02/93
!+        V5P2
!+   Modifications.
!
!history  P. CHAILLET (SOGREAH)
!+        21/08/96
!+        V5P2
!+   Modifications for FASTTABS.
!
!history  A. CABAL (SOGREAH)
!+        01/09/98
!+        V5P2
!+   Further modifications.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_STBTEL
      IMPLICIT NONE
!
!=======================================================================
!     PLANING AHEAD FOR THE REMOVAL OF OVER-CONSTRAINED TRIANGLES,
!       NPOIN AND NELEM2 ARE OVER-SIZED
!=======================================================================
!
      NPMAX  = NPOIN +   INT(0.1*NELEM)
      NELMAX = NELEM + 2*INT(0.1*NELEM)
      IF(DIV4) NPMAX  = NPMAX  + 3*NELEM
      IF(DIV4) NELMAX = NELMAX + 3*NELEM
!
      RETURN
      END
