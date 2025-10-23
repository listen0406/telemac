!> @brief MODELS THE INFLUENCE OF TURBULENCE ON THE
!!        SETTLING VELOCITY:
!!
!! @verbatim
!!                         (1+A*G)
!!                  WC= WC*________
!!                         (1+B*G*G)
!! @endverbatim
!!
!! @param[in,out] WC     SEDIMENT SETTLING VELOCITY
!! @param[in]     WCHU0  CONSTANT SEDIMENT SETTLING VELOCITY (M/S)
!! @param[in]     U      COMPONENT OF VELOCITY
!! @param[in]     V      COMPONENT OF VELOCITY
!! @param[in,out] TRAV1  WORK ARRAY
!! @param[in,out] TRAV2  WORK ARRAY
!! @param[in,out] TRAV3  WORK ARRAY
!! @param[in]     S      VOID STRUCTURE
!! @param[in,out] MESH3  3D MESH
!! @param[in]     IELM3  TYPE OF ELEMENT
!! @param[in]     NPOIN2 NUMBER OF POINTS IN 2D
!! @param[in]     NPLAN  NUMBER OF HORIZONTAL PLANES
!! @param[in]     TURBA  FLOCULATION COEFFICIENT
!! @param[in]     TURBB  COEFFICIENT RELATIVE TO FLOC DESTRUCTION
!! @param[in]     MSK    IF YES, THERE IS MASKED ELEMENTS
!! @param[in]     MASKEL MASKING OF ELEMENTS
!!                       =1. : NORMAL   =0. : MASKED ELEMENT
!! @param[in]     UETCAR USTAR**2 FOR BOTTOM
      SUBROUTINE WCTURB
     &(WC, WCHU0, U, V, TRAV1, TRAV2, TRAV3,
     & S, MESH3, IELM3, NPOIN2, NPLAN, TURBA, TURBB, MSK, MASKEL,
     & UETCAR)
!
      USE BIEF
      USE INTERFACE_TELEMAC3D, EX_WCTURB => WCTURB
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)           :: NPOIN2,NPLAN,IELM3
      DOUBLE PRECISION, INTENT(IN)  :: WCHU0,TURBA,TURBB
      LOGICAL, INTENT(IN)           :: MSK
      TYPE(BIEF_MESH), INTENT(INOUT):: MESH3
      TYPE(BIEF_OBJ), INTENT(INOUT) :: WC,TRAV1,TRAV2,TRAV3
      TYPE(BIEF_OBJ), INTENT(IN)    :: MASKEL,S,UETCAR,U,V
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!----------------------------------------------------------------------
!
!     COMPUTES THE VELOCITY GRADIENTS
!
      CALL VECTOR(TRAV1,'=','GRADF          Z',IELM3,1.D0,U,
     &            S,S,S,S,S,MESH3,MSK,MASKEL)
      CALL VECTOR(TRAV2,'=','GRADF          Z',IELM3,1.D0,V,
     &            S,S,S,S,S,MESH3,MSK,MASKEL)
      CALL VECTOR(TRAV3,'=','MASBAS          ',IELM3,1.D0,S,
     &            S,S,S,S,S,MESH3,MSK,MASKEL)
!
      IF(NCSIZE.GT.1) THEN
        CALL PARCOM(TRAV1, 2, MESH3)
        CALL PARCOM(TRAV2, 2, MESH3)
        CALL PARCOM(TRAV3, 2, MESH3)
      ENDIF
!
!  DU/DZ IS TRAV1; DV/DZ IS TRAV2
!
      CALL OS('X=Y/Z   ',X=TRAV1,Y=TRAV1,Z=TRAV3,
     &                   IOPT=2,INFINI=0.D0,ZERO=1.D-10)
      CALL OS('X=Y/Z   ',X=TRAV2,Y=TRAV2,Z=TRAV3,
     &                   IOPT=2,INFINI=0.D0,ZERO=1.D-10)
!
      CALL OS('X=XY    ',X=TRAV1,Y=TRAV1)
      CALL OS('X=XY    ',X=TRAV2,Y=TRAV2)
!
      CALL OS('X=X+Y   ',X=TRAV1,Y=TRAV2)
      CALL OS('X=SQR(Y)',X=TRAV2,Y=TRAV1)
!
!----------------------------------------------------------------------
!
!                           AUBORF * U_B * DU/DZ
!     COMPUTES  G  =  SQRT( --------------------- ) : TRAV3
!                             NU
!
      CALL CALCG(TRAV2%R,TRAV3%R,UETCAR%R,NPOIN2,NPLAN)
!
!----------------------------------------------------------------------
!
!     COMPUTES 1 + A G  : TRAV1
!
      CALL OS('X=CY    ',X=TRAV1,Y=TRAV3,C=TURBA)
      CALL OS('X=C     ',X=TRAV2,C=1.D0)
      CALL OS('X=X+Y   ',X=TRAV1,Y=TRAV2)
!
!     COMPUTES 1 + B G G  : TRAV2
!
      CALL OS('X=XY    ',X=TRAV3,Y=TRAV3)
      CALL OS('X=X+CY  ',X=TRAV2,Y=TRAV3,C=TURBB)
!
!     COMPUTES WC (...WITH WCHU0-BASE...)
!
      CALL OS('X=Y/Z   ',X=TRAV1,Y=TRAV1,Z=TRAV2,
     &                   IOPT=2,INFINI=0.D0,ZERO=1.D-10)
      CALL OS('X=CY    ',X=WC,Y=TRAV1,C=WCHU0)
!
!=======================================================================
!
      RETURN
      END
