!> @brief COMPUTES THE VECTOR X = U B     (ELEMENT BY ELEMENT).
!!
!! @verbatim
!!            MATRIX L IS HERE THE RESULT OF A DECOMPOSITION
!!            PERFORMED IN SUBROUTINE DECLDU.
!!            EACH ELEMENTARY MATRIX WAS FACTORISED IN THE FORM:
!!            LE X DE X UE
!!            LE : LOWER TRIANGULAR WITH 1 ON THE DIAGONAL
!!            DE : DIAGONAL
!!            UE : UPPER TRIANGULAR WITH 1 ON THE DIAGONAL
!!                                                T
!!            IF THE MATRIX IS SYMMETRICAL : LE =  UE
!! @endverbatim
!!
!! @verbatim
!!  MEANING OF IELM :
!!  TYPE OF ELEMENT      NUMBER OF POINTS      CODED IN THIS SUBROUTINE
!!  11 : P1 TRIANGLE            3                       YES
!!  12 : QUASI-BUBBLE TRIANGLE  4                       YES
!!  21 : Q1 QUADRILATERAL       4                       YES
!!  41 : TELEMAC-3D PRISMS      6                       YES
!! @endverbatim
!!
!! @param[in,out] X    SOLUTION OF THE SYSTEM AX = B
!! @param[in]     A    MATRIX IN LDU FORM
!! @param[in,out] B    RIGHT-HAND SIDE OF THE LINEAR SYSTEM TO BE SOLVED
!! @param[in]     DITR CHARACTER, IF  'D' : DIRECT MATRIX A CONSIDERED
!!                     'T' : TRANSPOSED MATRIX A CONSIDERED
!! @param[in,out] MESH MESH STRUCTURE
!! @param[in]     COPY IF .TRUE. B IS COPIED INTO X TO START WITH
      SUBROUTINE PUOG1
     &(X, A,B ,DITR,MESH,COPY)
!
      USE BIEF, EX_PUOG1 => PUOG1
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=1), INTENT(IN) :: DITR
!
      LOGICAL, INTENT(IN) :: COPY
!
!-----------------------------------------------------------------------
!
!  VECTORS STRUCTURES
!
      TYPE(BIEF_OBJ), INTENT(INOUT) :: X,B
!
!-----------------------------------------------------------------------
!
!  MESH STRUCTURE
!
      TYPE(BIEF_MESH), INTENT(INOUT) :: MESH
!
!-----------------------------------------------------------------------
!
!  MATRIX STRUCTURE
!
      TYPE(BIEF_OBJ), INTENT(IN) :: A
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELM,NPOIN,NELEM,NELMAX
      CHARACTER(LEN=1) :: TYPX
!
!-----------------------------------------------------------------------
!
      TYPX  = A%TYPEXT
      NPOIN = A%D%DIM1
      IELM  = A%ELMLIN
      NELEM = MESH%NELEM
      NELMAX= MESH%NELMAX
      CALL CPSTVC(B,X)
!
!-----------------------------------------------------------------------
!
! 1) DESCENT WITH RECOPY OF B IN X
!
      CALL TNOMER(X%R,A%X%R,TYPX,
     &     B%R,MESH%IKLE%I,NELEM,NELMAX,NPOIN,IELM,DITR,COPY,MESH%LV)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
