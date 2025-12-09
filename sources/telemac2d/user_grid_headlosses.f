!                   *******************************
                    SUBROUTINE USER_GRID_HEADLOSSES
!                   *******************************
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
!history  C.-T. PHAM (LNHE)
!+        14/05/2022
!+        V8P4
!+   Creation of user subroutine from old DRAGFO subroutine to provide
!+   an example of implementation
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| FUDRAG         |<--| DRAG FORCE ALONG X
!| FVDRAG         |<--| DRAG FORCE ALONG Y
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC2D, ONLY: X, Y, XGRID, YGRID, PTS_GRD,
     &  PROFBAR, ANGGRD, HAUGRD, NBAR, LRGBAR, AT, MESH, NELEM, UN, VN,
     &  T1, S, NGRID, LONGGRD, IUPGRD, HN, FU, IKLE, NPOIN,
     &  NELMAX, FMLGRD, VERTIC
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL, ONLY : P_SUM
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ), INTENT(INOUT) :: FUDRAG,FVDRAG
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,NSOM
      DOUBLE PRECISION UNORM,XSOM(4),YSOM(4)

!     INITIALISING FUDRAG, FVDRAG IF NOT DONE ALREADY BY DRAGFO
      IF(.NOT.VERTIC)THEN
        CALL CPSTVC(UN,FUDRAG)
        CALL CPSTVC(VN,FVDRAG)
        CALL OS('X=C     ',X=FUDRAG,C=0.D0)
        CALL OS('X=C     ',X=FVDRAG,C=0.D0)
      ENDIF
      
      WRITE(LU,*) 'ROUTINE USER_GRID_HEADLOSSES HAS TO BE MODIFIED'
      WRITE(LU,*) 'WITH GRID FORMULA = 0'
      CALL PLANTE(1)
      

      IF(.FALSE.)THEN
!     EXAMPLE... 
!     SEE ALSO USER_DRAGFO.F EXAMPLE
      
        NSOM = 4
        XSOM(1) = -10.D0
        XSOM(2) =  10.D0
        XSOM(3) =  10.D0
        XSOM(4) = -10.D0
        YSOM(1) = -21.D0
        YSOM(2) = -21.D0
        YSOM(3) =  21.D0
        YSOM(4) =  21.D0
        
        DO I=1,BIEF_NBPTS(11,MESH)
          IF(INPOLY(X(I),Y(I),XSOM,YSOM,NSOM)) THEN
            UNORM = SQRT(UN%R(I)**2+VN%R(I)**2)
            FUDRAG%R(I) =  - 0.5 * UNORM ** 2
            FVDRAG%R(I) =  - 0.5 * UNORM ** 2
          ENDIF
        ENDDO
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
