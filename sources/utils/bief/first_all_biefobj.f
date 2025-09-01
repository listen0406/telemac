!> @brief Allocates a BIEF_OBJ object which is itself a component of a
!!        BIEF_OBJ. Nullifies all pointers in this BIEF_OBJ structure.
!!        This is not done by compilers.
!!
!! @param[in,out] OBJ BIEF_OBJ TO BE ALLOCATED
      SUBROUTINE FIRST_ALL_BIEFOBJ
     &(OBJ)
!
      USE BIEF, EX_FIRST_ALL_BIEFOBJ => FIRST_ALL_BIEFOBJ
!
      USE DECLARATIONS_SPECIAL
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ), POINTER, INTENT(INOUT) :: OBJ
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!-----------------------------------------------------------------------
!
        ALLOCATE(OBJ)
!       NULLIFYING ALL POINTERS OF BIEF_OBJ STRUCTURE
        NULLIFY(OBJ%R)
        NULLIFY(OBJ%D)
        NULLIFY(OBJ%E)
        NULLIFY(OBJ%X)
        NULLIFY(OBJ%I)
        NULLIFY(OBJ%ADR)
!
!-----------------------------------------------------------------------
!
      RETURN
      END

