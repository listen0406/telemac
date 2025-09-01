!> @brief MATRIX VECTOR OPERATIONS.
!!
!! @verbatim
!!   OP IS A STRING OF 8 CHARACTERS, WHICH INDICATES THE OPERATION TO BE
!!   PERFORMED ON VECTORS X,Y AND MATRIX M.
!!   THE RESULT IS VECTOR X (A NON-ASSEMBLED PART OF WHICH CAN BE IN
!!   ARRAY W IF LEGO = .FALSE.)
!!   THESE OPERATIONS ARE DIFFERENTS DEPENDING ON THE DIAGONAL TYPE
!!   AND THE OFF-DIAGONAL TERMS TYPE.
!!   IMPLEMENTED OPERATIONS :
!!      OP = 'X=AY    '  : X = AY
!!      OP = 'X=X+AY  '  : X = X + AY
!!      OP = 'X=X-AY  '  : X = X - AY
!!      OP = 'X=X+CAY '  : X = X + C AY
!!      OP = 'X=TAY   '  : X = TA Y (TA: TRANSPOSE OF A)
!!      OP = 'X=X+TAY '  : X = X + TA Y
!!      OP = 'X=X-TAY '  : X = X - TA Y
!!      OP = 'X=X+CTAY'  : X = X + C TA Y
!! @endverbatim
!!
!! @param[in]     OP   THE OPERATION TO BE DONE
!! @param[in,out] X    RESULTING VECTOR OR BLOCK OF VECTORS
!! @param[in]     A    MATRIX OR BLOCK OF MATRICES
!! @param[in]     Y    GIVEN VECTOR OR BLOCK OF VECTORS
!! @param[in]     C    A GIVEN CONSTANT
!! @param[in,out] MESH MESH STRUCTURE
      SUBROUTINE MATRBL
     &( OP , X , A , Y , C , MESH )
!
      USE BIEF, EX_MATRBL => MATRBL
      USE DECLARATIONS_TELEMAC, ONLY : MODASS
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=8), INTENT(IN)   :: OP
      TYPE(BIEF_OBJ), INTENT(INOUT)  :: X
      TYPE(BIEF_OBJ), INTENT(IN)     :: A,Y
      DOUBLE PRECISION, INTENT(IN)   :: C
      TYPE(BIEF_MESH), INTENT(INOUT) :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER S
!
!-----------------------------------------------------------------------
!
!     CASE WHERE THE STRUCTURES ARE BLOCKS
!
      IF(A%TYPE.EQ.4) THEN
!
        S = X%N
!
        IF(S.EQ.1) THEN
!
          CALL MATVEC( OP,X%ADR(1)%P,A%ADR(1)%P,Y%ADR(1)%P,C,MESH)
!
        ELSEIF(S.EQ.2) THEN
!
          IF(OP(1:8).EQ.'X=AY    ') THEN
            CALL MATVEC('X=AY    ',
     &      X%ADR(1)%P,A%ADR(1)%P,Y%ADR(1)%P,C,MESH,LEGO=.FALSE.)
            CALL MATVEC('X=X+AY  ',
     &      X%ADR(1)%P,A%ADR(2)%P,Y%ADR(2)%P,C,MESH,LEGO=.TRUE.)
            CALL MATVEC('X=AY    ',
     &      X%ADR(2)%P,A%ADR(3)%P,Y%ADR(1)%P,C,MESH,LEGO=.FALSE.)
            CALL MATVEC('X=X+AY  ',
     &      X%ADR(2)%P,A%ADR(4)%P,Y%ADR(2)%P,C,MESH,LEGO=.TRUE.)
          ELSEIF(OP(1:8).EQ.'X=TAY   ') THEN
            CALL MATVEC('X=TAY   ',
     &      X%ADR(1)%P,A%ADR(1)%P,Y%ADR(1)%P,C,MESH,LEGO=.FALSE.)
            CALL MATVEC('X=X+TAY ',
     &      X%ADR(1)%P,A%ADR(3)%P,Y%ADR(2)%P,C,MESH,LEGO=.TRUE.)
            CALL MATVEC('X=TAY   ',
     &      X%ADR(2)%P,A%ADR(2)%P,Y%ADR(1)%P,C,MESH,LEGO=.FALSE.)
            CALL MATVEC('X=X+TAY ',
     &      X%ADR(2)%P,A%ADR(4)%P,Y%ADR(2)%P,C,MESH,LEGO=.TRUE.)
!
          ELSE
            WRITE(LU,11) OP
            CALL PLANTE(1)
            STOP
          ENDIF
!
        ELSEIF(S.EQ.3) THEN
!
          IF(OP(1:8).EQ.'X=AY    ') THEN
            CALL MATVEC('X=AY    ',
     &      X%ADR(1)%P,A%ADR(1)%P,Y%ADR(1)%P,C,MESH,LEGO=.FALSE.)
            CALL MATVEC('X=X+AY  ',
     &      X%ADR(1)%P,A%ADR(2)%P,Y%ADR(2)%P,C,MESH,LEGO=.FALSE.)
            CALL MATVEC('X=X+AY  ',
     &      X%ADR(1)%P,A%ADR(3)%P,Y%ADR(3)%P,C,MESH,LEGO=.TRUE.)
            CALL MATVEC('X=AY    ',
     &      X%ADR(2)%P,A%ADR(4)%P,Y%ADR(1)%P,C,MESH,LEGO=.FALSE.)
            CALL MATVEC('X=X+AY  ',
     &      X%ADR(2)%P,A%ADR(5)%P,Y%ADR(2)%P,C,MESH,LEGO=.FALSE.)
            CALL MATVEC('X=X+AY  ',
     &      X%ADR(2)%P,A%ADR(6)%P,Y%ADR(3)%P,C,MESH,LEGO=.TRUE. )
            CALL MATVEC('X=AY    ',
     &      X%ADR(3)%P,A%ADR(7)%P,Y%ADR(1)%P,C,MESH,LEGO=.FALSE.)
            CALL MATVEC('X=X+AY  ',
     &      X%ADR(3)%P,A%ADR(8)%P,Y%ADR(2)%P,C,MESH,LEGO=.FALSE.)
            CALL MATVEC('X=X+AY  ',
     &      X%ADR(3)%P,A%ADR(9)%P,Y%ADR(3)%P,C,MESH,LEGO=.TRUE.)
          ELSEIF(OP(1:8).EQ.'X=TAY   ') THEN
            CALL MATVEC('X=TAY   ',
     &      X%ADR(1)%P,A%ADR(1)%P,Y%ADR(1)%P,C,MESH,LEGO=.FALSE.)
            CALL MATVEC('X=X+TAY ',
     &      X%ADR(1)%P,A%ADR(4)%P,Y%ADR(2)%P,C,MESH,LEGO=.FALSE.)
            CALL MATVEC('X=X+TAY ',
     &      X%ADR(1)%P,A%ADR(7)%P,Y%ADR(3)%P,C,MESH,LEGO=.TRUE.)
            CALL MATVEC('X=TAY   ',
     &      X%ADR(2)%P,A%ADR(2)%P,Y%ADR(1)%P,C,MESH,LEGO=.FALSE.)
            CALL MATVEC('X=X+TAY ',
     &      X%ADR(2)%P,A%ADR(5)%P,Y%ADR(2)%P,C,MESH,LEGO=.FALSE.)
            CALL MATVEC('X=X+TAY ',
     &      X%ADR(2)%P,A%ADR(8)%P,Y%ADR(3)%P,C,MESH,LEGO=.TRUE.)
            CALL MATVEC('X=TAY   ',
     &      X%ADR(3)%P,A%ADR(3)%P,Y%ADR(1)%P,C,MESH,LEGO=.FALSE.)
            CALL MATVEC('X=X+TAY ',
     &      X%ADR(3)%P,A%ADR(6)%P,Y%ADR(2)%P,C,MESH,LEGO=.FALSE.)
            CALL MATVEC('X=X+TAY ',
     &      X%ADR(3)%P,A%ADR(9)%P,Y%ADR(3)%P,C,MESH,LEGO=.TRUE.)
!
          ELSE
            WRITE(LU,11) OP
11          FORMAT(1X,'MATRBL (BIEF) : UNKNOWN OPERATION  : ',A8)
            CALL PLANTE(0)
            STOP
          ENDIF
!
        ELSE
!
          WRITE(LU,151) S
          WRITE(LU,60) X%NAME,X%TYPE
          WRITE(LU,61) Y%NAME,Y%TYPE
          WRITE(LU,62) A%NAME,A%TYPE
          WRITE(LU,63)
151       FORMAT(1X,'MATRBL (BIEF) : TOO MANY VECTORS          :',1I6)
          CALL PLANTE(1)
          STOP
!
        ENDIF
!
!-----------------------------------------------------------------------
!
!  CASE WHERE THE STRUCTURES ARE NOT BLOCKS
!
      ELSEIF(A%TYPE.EQ.3.AND.X%TYPE.EQ.4.AND.Y%TYPE.EQ.4) THEN
!
        CALL MATVEC( OP , X%ADR(1)%P , A , Y%ADR(1)%P , C , MESH )
!
!-----------------------------------------------------------------------
!
      ELSEIF(A%TYPE.EQ.3.AND.X%TYPE.EQ.2.AND.Y%TYPE.EQ.2) THEN
!
        CALL MATVEC( OP , X          , A , Y          , C , MESH )
!
!-----------------------------------------------------------------------
!
!  ERROR
!
      ELSE
!
        WRITE(LU,60) X%NAME,X%TYPE
        WRITE(LU,61) Y%NAME,Y%TYPE
        WRITE(LU,62) A%NAME,A%TYPE
        WRITE(LU,63)
60      FORMAT(1X,'MATRBL (BIEF) : NAME OF X : ',A6,'  TYPE : ',1I6)
61      FORMAT(1X,'                NAME OF Y : ',A6,'  TYPE : ',1I6)
62      FORMAT(1X,'                NAME OF A : ',A6,'  TYPE : ',1I6)
63      FORMAT(1X,'                NOT IMPLEMENTED')
        CALL PLANTE(1)
        STOP
!
      ENDIF
!
!-----------------------------------------------------------------------
!
!  COMPLEMENTS THE VECTOR (PARALLEL MODE)
!
      IF(NCSIZE.GT.1) THEN
        IF (MODASS .EQ. 1) THEN
          CALL PARCOM(X,2,MESH)
        ELSEIF (MODASS .EQ. 3) THEN
          CALL PARCOM_COMP(X,X%ADR(1)%P%E,2,MESH)
        ENDIF
      ENDIF
      IF (MODASS .EQ.3)THEN
        X%ADR(1)%P%R=X%ADR(1)%P%R+X%ADR(1)%P%E
        X%ADR(1)%P%E=0.D0
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
