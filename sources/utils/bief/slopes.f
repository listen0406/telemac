!> @brief COMPUTES THE COEFFICIENT 1 / COS(ALFA)
!!        WHERE ALFA IS THE SLOPE OF A TRIANGULAR ELEMENT.
!!        THIS COEFFICIENT IS USED IN THE BOTTOM FRICTION
!!        TERM.
!!
!! @warning THE JACOBIAN MUST BE POSITIVE
!!
!! @param[in,out] COEF RESULT
!! @param[in]     Z    BOTTOM ELEVATIONS
!! @param[in]     MESH MESH STRUCTURE
      SUBROUTINE SLOPES
     &(COEF,Z,MESH)
!
      USE BIEF, EX_SLOPES => SLOPES
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!!++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
!
!  STRUCTURES OF VECTOR
!
      TYPE(BIEF_OBJ), INTENT(INOUT) :: COEF
      TYPE(BIEF_OBJ), INTENT(IN)    :: Z
!
!-----------------------------------------------------------------------
!
!  MESH STRUCTURE
!
      TYPE(BIEF_MESH), INTENT(IN)   :: MESH
!
!!++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
!
      INTEGER NELEM,NELMAX,IELM
!
!-----------------------------------------------------------------------
!
      IELM   = MESH%TYPELM
      NELEM  = MESH%NELEM
      NELMAX = MESH%NELMAX
!
!-----------------------------------------------------------------------
!
      COEF%ELM = IELM
      COEF%DIM1= BIEF_NBPTS(IELM,MESH)
!
!-----------------------------------------------------------------------
!
      IF(IELM.EQ.10) THEN
        CALL SLOP10(COEF%R,MESH%XEL%R,MESH%YEL%R,
     &              Z%R,MESH%IKLE%I,NELEM,NELMAX)
      ELSE
        WRITE(LU,301) MESH%TYPELM
301     FORMAT(1X,'SLOPES (BIEF) : UNKNOWN ELEMENT:',1I6)
        CALL PLANTE(0)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
