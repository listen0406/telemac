!> @brief USER SUBROUTINE TO CUSTOMIZE THE HINDERING FORMULATIONS
!!
!! @param[in,out] WCHU   SEDIMENT SETTLING VELOCITY
!! @param[in,out] C      CONCENTRATION OF SED AT NODES
!!                       (ACTUALLY TRAV1 BIEF OBJECT WORK ARRAY)
!! @param[in]     CINI   THRESHOLD CONCENTRATION FOR HINDERING TO START
!! @param[in]     CGEL   SEDIMENT CONCENTRATION AT WHICH SEDIMENT FORMS
!!                       A WEAK SOIL (KG/M3)
!! @param[in]     NPOIN3 NUMBER OF 3D NODES
      SUBROUTINE USER_HINDERING_FORMULA
     &(WCHU,C,CINI,CGEL,NPOIN3)
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ), INTENT(INOUT) :: C
      INTEGER, INTENT(IN)           :: NPOIN3
      DOUBLE PRECISION, INTENT(INOUT) :: WCHU(NPOIN3)
      DOUBLE PRECISION, INTENT(IN)  :: CINI, CGEL
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!-----------------------------------------------------------------------
!
      WRITE(LU,*) 'USER_HINDERING_FORMULA HAS TO BE MODIFIED'
      WRITE(LU,*) 'IF CHOOSING HINDERED SETTLING FORMULA = 0'
      WRITE(LU,*) '(I.E. USER DEFINED FORMULA)'
      CALL PLANTE(1)
      STOP
!
!-----------------------------------------------------------------------
!
      RETURN
      END
