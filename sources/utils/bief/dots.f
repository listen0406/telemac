!> @brief SCALAR PRODUCT OF TWO OBJECTS, WHICH CAN BE:
!!        TWO VECTORS STRUCTURES, OR
!!        TWO VECTOR BLOCKS STRUCTURES OF IDENTICAL NUMBER AND
!!        CHARACTERISTICS.
!!
!! @warning IF THE VECTORS HAVE A SECOND DIMENSION, IT IS IGNORED
!!          FOR THE TIME BEING
!!
!! @param[in]     X FIRST VECTOR OR BLOCK
!! @param[in]     Y SECOND VECTOR OR BLOCK
      DOUBLE PRECISION FUNCTION DOTS
     &( X , Y )
!
      USE BIEF, EX_DOTS => DOTS
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ), INTENT(IN) :: X,Y
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IBL
!
!-----------------------------------------------------------------------
!
!     CASE WHERE THE STRUCTURES ARE BLOCKS
!
      IF(X%TYPE.EQ.4) THEN
!
        DOTS = 0.D0
        DO IBL = 1 , X%N
          DOTS=DOTS+DOT(X%ADR(IBL)%P%DIM1,X%ADR(IBL)%P%R,Y%ADR(IBL)%P%R)
        ENDDO
!
!-----------------------------------------------------------------------
!
!       CASE WHERE THE STRUCTURES ARE NOT BLOCKS
!       IT ASSUMES THAT Y HAS THE SAME TYPE AS X
!
      ELSEIF(X%TYPE.EQ.2) THEN
!
        DOTS = DOT(X%DIM1,X%R,Y%R)
!
!-----------------------------------------------------------------------
!
!     ERROR
!
      ELSE
!
        WRITE(LU,60) X%NAME,X%TYPE
        WRITE(LU,61) Y%NAME,Y%TYPE
        WRITE(LU,63)
60      FORMAT(1X,'DOTS (BIEF) : NAME OF X : ',A6,'  TYPE : ',1I6)
61      FORMAT(1X,'              NAME OF Y : ',A6,'  TYPE : ',1I6)
63      FORMAT(1X,'              NOT IMPLEMENTED')
        CALL PLANTE(1)
        STOP
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
