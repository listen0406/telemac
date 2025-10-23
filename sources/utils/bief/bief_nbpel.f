!> @brief GIVES THE NUMBER OF NODES PER ELEMENT,
!!        FOR EACH TYPE OF ELEMENT.
!!
!! @param[in]     IELM TYPE OF ELEMENT
!! @param[in]     MESH MESH STRUCTURE
      INTEGER FUNCTION BIEF_NBPEL
     &(IELM,MESH)
!
      USE BIEF_DEF
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELM
      TYPE(BIEF_MESH), INTENT(IN) :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IF(IELM.LT.0.OR.IELM.GT.81) THEN
        WRITE(LU,201) IELM
 201    FORMAT(1X,'BIEF_NBPEL: WRONG ARGUMENT: ',1I6)
        CALL PLANTE(1)
        STOP
      ELSE
        BIEF_NBPEL = MESH%NDS(IELM,3)
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
