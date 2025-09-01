!> @brief GIVES THE NUMBER OF SEGMENTS PER ELEMENT
!!        FOR EACH TYPE OF ELEMENT.
!!
!! @param[in]     IELM TYPE OF ELEMENT
!! @param[in]     MESH MESH STRUCTURE
      INTEGER FUNCTION BIEF_NBSEGEL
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
 201    FORMAT(1X,'BIEF_NBSEGEL: WRONG ARGUMENT: ',1I6)
        CALL PLANTE(1)
        STOP
      ELSE
        BIEF_NBSEGEL = MESH%NDS(IELM,6)
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
