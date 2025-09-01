!> @brief SOLVES THE SYSTEM U X = B (ELEMENT BY ELEMENT).
!!
!! @verbatim
!!            THE MATRIX L IS HERE THE RESULT OF A DECOMPOSITION
!!            DONE IN SUBROUTINE DECLDU
!!            EACH ELEMENTARY MATRIX WAS FACTORISED IN THE FORM:
!!            LE X DE X UE
!!            LE : LOWER TRIANGULAR WITH 1S ON THE DIAGONAL
!!            DE : DIAGONAL
!!            UE : UPPER TRIANGULAR WITH 1S ON THE DIAGONAL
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
!! @param[in,out] X    SOLUTION OF SYSTEM AX = B
!! @param[in]     A    MATRIX A IN LDU FORM
!! @param[in]     B    RIGHT-HAND SIDE OF THE SYSTEM
!! @param[in]     DITR OPTION  'D' : MATRIX A IS TAKEN
!!                     'T' : MATRIX TRANSPOSED(A)
!! @param[in]     MESH MESH STRUCTURE
!! @param[in]     COPY IF YES. B IS FIRST COPIED ON X
      SUBROUTINE GOUP1
     &(X, A,B ,DITR,MESH,COPY)
!
      USE BIEF, EX_GOUP1 => GOUP1
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ), INTENT(INOUT) :: X
      TYPE(BIEF_OBJ), INTENT(IN) :: B
      TYPE(BIEF_OBJ), INTENT(IN) :: A
      TYPE(BIEF_MESH), INTENT(IN)   :: MESH
      CHARACTER(LEN=1), INTENT(IN)  :: DITR
      LOGICAL, INTENT(IN) :: COPY
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELM,NPOIN,NELEM,NELMAX
!
      CHARACTER(LEN=1) TYPX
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
! 1) DESCENT WITH COPY OF B IN X
!
      IF(A%STO.EQ.1) THEN
        CALL REMONT(X%R, A%X%R,TYPX,
     &       B%R,MESH%IKLE%I,NELEM,NELMAX,NPOIN,IELM,DITR,COPY,MESH%LV)
      ELSEIF(A%STO.EQ.3) THEN
        CALL REMSEG(X%R, A%X%R,TYPX,
     &       B%R,MESH%GLOSEG%I,MESH%NSEG,NPOIN,DITR,COPY)
      ELSE
        WRITE(LU,*) 'GOUP1, CASE NOT IMPLEMENTED'
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
