!> @brief GIVES THE NUMBER OF SIDES PER ELEMENT,
!!        3 FOR A TRIANGLE FOR EXAMPLE.
!!
!! @param[in]     IELM TYPE OF ELEMENT
!! @param[in]     MESH MESH STRUCTURE
      INTEGER FUNCTION BIEF_NBFEL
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
 201    FORMAT(1X,'BIEF_NBFEL: WRONG ARGUMENT: ',1I6)
        CALL PLANTE(1)
        STOP
      ENDIF
!
      BIEF_NBFEL = MESH%NDS(IELM,4)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
