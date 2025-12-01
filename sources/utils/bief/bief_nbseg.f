!> @brief GIVES THE NUMBER OF SEGMENTS IN THE MESH
!!        FOR A TYPE OF ELEMENT.
!!
!! @param[in]     IELM TYPE OF ELEMENT
!! @param[in]     MESH MESH STRUCTURE
      INTEGER FUNCTION BIEF_NBSEG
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
      IF(IELM.LT.0.OR.IELM.GT.81.OR.IELM.EQ.71) THEN
        WRITE(LU,201) IELM
 201    FORMAT(1X,'BIEF_NBSEG: WRONG ARGUMENT: ',1I6)
        CALL PLANTE(1)
        STOP
      ENDIF
!
      BIEF_NBSEG = MESH%NDS(IELM,2)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
