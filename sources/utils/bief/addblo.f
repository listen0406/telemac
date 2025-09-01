!> @brief ADDS AN OBJECT TO A BLOCK STRUCTURE (WHICH IS A LIST)
!!
!! @param[in,out] BLOC FORTRAN NAME OF BLOCK
!! @param[in]     OBJ  BIEF_OBJ STRUCTURE TO BE ADDED IN THE BLOCK
      SUBROUTINE ADDBLO
     &( BLOC , OBJ )
!
      USE BIEF, EX_ADDBLO => ADDBLO
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ), INTENT(INOUT)      :: BLOC
      TYPE(BIEF_OBJ), INTENT(IN), TARGET :: OBJ
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     INCREASES THE NUMBER OF OBJECTS IN THE BLOCK
!
      BLOC%N = BLOC%N + 1
      IF(BLOC%N.GT.BLOC%MAXBLOCK) THEN
        WRITE(LU,*) 'ADDBLO : ',OBJ%NAME,' TOO SMALL'
        WRITE(LU,*) '         INCREASE MAXBLOCK IN ALLBLO'
        WRITE(LU,*) '         (CURRENTLY : ',BLOC%MAXBLOCK,')'
        CALL PLANTE(1)
        STOP
      ENDIF
!
!     ASSIGNS THE TARGET OBJ TO THE POINTER OF RANK BLOC%N
!
      BLOC%ADR(BLOC%N)%P => OBJ
!
!-----------------------------------------------------------------------
!
      RETURN
      END
