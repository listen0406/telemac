!> @brief DEALLOCATES MEMORY FOR A REAL MATRIX STRUCTURE.
!!
!! @param[in,out] MAT THE MATRIX TO BE DEALLOCATED
      SUBROUTINE BIEF_DEALLMAT
     &(MAT)
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ)  , INTENT(INOUT) :: MAT
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CALL BIEF_DEALLVEC(MAT%D)
      DEALLOCATE(MAT%D)
      NULLIFY(MAT%D)
      CALL BIEF_DEALLVEC(MAT%X)
      DEALLOCATE(MAT%X)
      NULLIFY(MAT%X)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
