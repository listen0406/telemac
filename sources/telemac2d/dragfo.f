!                   *****************
                    SUBROUTINE DRAGFO
!                   *****************
!
     &(FUDRAG,FVDRAG)
!
!***********************************************************************
! TELEMAC2D   V8P4
!***********************************************************************
!
!brief    ADDS THE DRAG FORCE OF VERTICAL STRUCTURES IN THE
!+                MOMENTUM EQUATION.
!code
!+  FU IS THEN USED IN THE EQUATION AS FOLLOWS :
!+
!+  DU/DT + U GRAD(U) = - G * GRAD(FREE SURFACE) +..... + FU_IMP * U
!+
!+  AND THE TERM FU_IMP * U IS TREATED IMPLICITLY.
!
!warning  USER SUBROUTINE
!
!history  J-M HERVOUET
!+        01/03/1990
!+        V5P2
!+
!
!history  N.DURAND (HRW), S.E.BOURBAN (HRW)
!+        13/07/2010
!+        V6P0
!+   Translation of French comments within the FORTRAN sources into
!+   English comments
!
!history  N.DURAND (HRW), S.E.BOURBAN (HRW)
!+        21/08/2010
!+        V6P0
!+   Creation of DOXYGEN tags for automated documentation and
!+   cross-referencing of the FORTRAN sources
!
!history  J,RIEHME (ADJOINTWARE)
!+        November 2016
!+        V7P2
!+   Replaced EXTERNAL statements to parallel functions / subroutines
!+   by the INTERFACE_PARALLEL
!
!history  C-T PHAM (LNHE)
!+        22/05/2022
!+        V8P4
!+   Call to user subroutine USER_DRAGFO where the drag force is to be
!+   defined (commented example in sources, uncommented in examples)
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| FUDRAG         |<--| DRAG FORCE ALONG X
!| FVDRAG         |<--| DRAG FORCE ALONG Y
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC2D
      USE DECLARATIONS_GAIA, ONLY: VEG_SHIELDS,H_VEG,D_VEG,M_VEG
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ), INTENT(INOUT) :: FUDRAG,FVDRAG
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
      DOUBLE PRECISION RATIO_VEG,UNORM,ETA_VEG
      DOUBLE PRECISION, PARAMETER :: CD = 1.D0
	  DOUBLE PRECISION, PARAMETER :: HMIND = 0.01D0
!
!-----------------------------------------------------------------------
!
      IF(INCLUS(COUPLING,'GAIA').AND.VEG_SHIELDS) THEN
!       COMPUTATION OF DRAG FORCE WITH VEGETATION
!       SEE LI JIAZE PHD THESIS
!
        CALL CPSTVC(UN,FUDRAG)
        CALL CPSTVC(VN,FVDRAG)
        CALL OS('X=0     ', X=FUDRAG)
        CALL OS('X=0     ', X=FVDRAG)
        CALL OS('X=0     ', X=T1)
!-----------------------------------------------------------------------
!
        DO I=1,NPOIN
!         M_VEG FROM INTEGER TO DOUBLE PRECISION TO ALLOW USE OF SQRT
          T1%R(I)=DBLE(M_VEG%I(I))
!         COMPUTATION ONLY FOR ZONES WITH VEGETATION
          IF(M_VEG%I(I).GT.0) THEN
!           THRESHOLD ON H TO COMPUTE DRAG FORCE
            IF(HN%R(I).GT.HMIND) THEN
              RATIO_VEG = MIN(HN%R(I),H_VEG%R(I))/HN%R(I)
              ETA_VEG = (1.0-D_VEG%R(I)*SQRT(T1%R(I)))/
     &                  (1.0-D_VEG%R(I)*SQRT(T1%R(I))*RATIO_VEG)
              UNORM = SQRT(UN%R(I)**2+VN%R(I)**2)*ETA_VEG**2*RATIO_VEG
              FUDRAG%R(I) =  -0.5D0*D_VEG%R(I)*T1%R(I)*CD*UNORM
     &                       * RATIO_VEG
              FVDRAG%R(I) =  -0.5D0*D_VEG%R(I)*T1%R(I)*CD*UNORM
     &                       * RATIO_VEG
            ENDIF
          ENDIF
        ENDDO
!
      ELSE
        CALL USER_DRAGFO(FUDRAG,FVDRAG)
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
