!> @brief ADDS THE DRAG FORCE OF FINE GRIDS IN THE MOMENTUM EQUATION.
!!
!! @verbatim
!!  FU IS THEN USED IN THE EQUATION AS FOLLOWS :
!!  DU/DT + U GRAD(U) = - G * GRAD(FREE SURFACE) +..... + FU_IMP * U
!!  AND THE TERM FU_IMP * U IS TREATED IMPLICITLY.
!! @endverbatim
!!
!! @warning USER SUBROUTINE
!!
!! @param[in,out] FUDRAG DRAG FORCE ALONG X
!! @param[in,out] FVDRAG DRAG FORCE ALONG Y
      SUBROUTINE USER_GRID_HEADLOSSES
     &(FUDRAG,FVDRAG)
!
      USE BIEF
      USE DECLARATIONS_TELEMAC2D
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
!      INTEGER I,NSOM
!      DOUBLE PRECISION UNORM,XSOM(4),YSOM(4)
!
!     INITIALISING FUDRAG, FVDRAG IF NOT DONE ALREADY BY DRAGFO
!
      IF(.NOT.VERTIC) THEN
        CALL CPSTVC(UN,FUDRAG)
        CALL CPSTVC(VN,FVDRAG)
        CALL OS('X=C     ', X=FUDRAG, C=0.D0)
        CALL OS('X=C     ', X=FVDRAG, C=0.D0)
      ENDIF

      WRITE(LU,*) 'SUBROUTINE USER_GRID_HEADLOSSES HAS TO BE MODIFIED'
      WRITE(LU,*) 'WITH GRID FORMULA = 0'
      CALL PLANTE(1)
!
!-----------------------------------------------------------------------
!
!!     EXAMPLE : DRAGFORCE IS SET IN A QUADRILATERAL DEFINED BY
!!               4 NODES
!!     SURFACE OF 20 X 40 CENTERED ON (0,0)
!!
!      NSOM = 4
!      XSOM(1) = -10.D0
!      XSOM(2) =  10.D0
!      XSOM(3) =  10.D0
!      XSOM(4) = -10.D0
!      YSOM(1) = -21.D0
!      YSOM(2) = -21.D0
!      YSOM(3) =  21.D0
!      YSOM(4) =  21.D0
!
!-----------------------------------------------------------------------
!
!!     P1 POINTS
!!
!      DO I=1,BIEF_NBPTS(11,MESH)
!        IF(INPOLY(X(I),Y(I),XSOM,YSOM,NSOM)) THEN
!          UNORM = SQRT(UN%R(I)**2+VN%R(I)**2)
!          FUDRAG%R(I) = -0.5D0*UNORM**2
!          FVDRAG%R(I) = -0.5D0*UNORM**2
!        ENDIF
!      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
