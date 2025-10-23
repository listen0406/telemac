!> @brief SOLVES THE SYSTEM L X = B (ELEMENT BY ELEMENT).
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
      SUBROUTINE GODOWN
     &(X, A,B ,DITR,MESH,COPY)
!
      USE BIEF, EX_GODOWN => GODOWN
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ), INTENT(INOUT) :: X
      TYPE(BIEF_OBJ), INTENT(IN)    :: B,A
      TYPE(BIEF_MESH), INTENT(IN)   :: MESH
      CHARACTER(LEN=1), INTENT(IN)  :: DITR
      LOGICAL, INTENT(IN) :: COPY
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER S,SA,I
!
!-----------------------------------------------------------------------
!
      IF(X%TYPE.EQ.4) THEN
        S = X%N
      ELSE
        S = 0
      ENDIF
!
!     CASE WHERE THE SYSTEM IS A BLOCK BUT WHERE ONLY ONE
!     PRECONDITIONING MATRIX IS USED
!
      IF(A%TYPE.EQ.3) THEN
        SA = 0
      ELSEIF(A%TYPE.EQ.4) THEN
        SA = A%N
      ELSE
        WRITE(LU,400) A%TYPE
400     FORMAT(1X,'GODOWN (BIEF) :',1I6,' UNEXPECTED TYPE FOR A.')
        CALL PLANTE(0)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
      IF(S.EQ.0.AND.SA.EQ.0) THEN
!
!     CASE WHERE A IS A SIMPLE MATRIX AND X A SIMPLE VECTOR
!
        CALL GODWN1(X, A,B ,DITR,MESH,COPY)
!
      ELSEIF(S.GT.0.AND.S.EQ.SA) THEN
!
!     CASE WHERE BLOCK A ONLY HAS DIAGONALS
!
        DO I=1,S
          CALL GODWN1(X%ADR(I)%P,
     &                A%ADR(I)%P,
     &                B%ADR(I)%P,
     &                DITR,MESH,COPY)
        ENDDO ! I
!
      ELSEIF(S.GT.0.AND.S**2.EQ.SA) THEN
!
!     CASE WHERE BLOCK A HAS AS MANY MATRICES AS THE WHOLE SYSTEM :
!     ONLY CONSIDERS THE DIAGONALS
!
        DO I=1,S
          CALL GODWN1(X%ADR(I)%P,
     &                A%ADR(1+(S+1)*(I-1))%P,
     &                B%ADR(I)%P,
     &                DITR,MESH,COPY)
        ENDDO ! I
!
!     CASE WHERE A IS A SINGLE MATRIX AND X A BLOCK
!
      ELSEIF(S.GT.0.AND.SA.EQ.0) THEN
!
        DO I=1,S
          CALL GODWN1(X%ADR(I)%P,
     &                A,
     &                B%ADR(I)%P,
     &                DITR,MESH,COPY)
        ENDDO ! I
!
      ELSE
        WRITE(LU,401)
401     FORMAT(1X,'GODOWN (BIEF) : UNEXPECTED CASE')
        CALL PLANTE(0)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
