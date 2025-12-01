!> @brief DEALLOCATES MEMORY FOR A VECTOR STRUCTURE.
!!
!! @param[in,out] VEC VECTOR TO BE DEALLOCATED
      SUBROUTINE BIEF_DEALLVEC
     &(VEC)
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ)  , INTENT(INOUT) :: VEC
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IF(VEC%NAT.EQ.1) THEN
        IF(ASSOCIATED(VEC%R)) DEALLOCATE(VEC%R)
      ELSEIF(VEC%NAT.EQ.2) THEN
        IF(ASSOCIATED(VEC%I)) DEALLOCATE(VEC%I)
      ELSEIF(VEC%NAT.EQ.3) THEN
        IF(ASSOCIATED(VEC%R)) DEALLOCATE(VEC%R)
        IF(ASSOCIATED(VEC%I)) DEALLOCATE(VEC%I)
      ELSE
        WRITE(LU,*) 'UNKNOWN NAT IN BIEF_DEALLVEC FOR :', VEC%NAME
        CALL PLANTE(1)
        STOP
      ENDIF
      NULLIFY(VEC%R)
      NULLIFY(VEC%I)
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE BIEF_DEALLVEC
