!> @brief GIVES THE NUMBER OF NODES IN THE MESH
!!        FOR A TYPE OF ELEMENT.
!!
!! @param[in]     IELM TYPE OF ELEMENT
!! @param[in]     MESH MESH STRUCTURE
      INTEGER FUNCTION BIEF_NBPTS
     &(IELM,MESH)
!
      USE BIEF_DEF
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)         :: IELM
      TYPE(BIEF_MESH), INTENT(IN) :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IF(IELM.LT.0.OR.IELM.GT.81) THEN
        WRITE(LU,201) IELM
 201    FORMAT(1X,'BIEF_NBPTS: WRONG ARGUMENT: ',1I6)
        CALL PLANTE(1)
        STOP
      ENDIF
!
      BIEF_NBPTS = MESH%NDS(IELM,1)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
