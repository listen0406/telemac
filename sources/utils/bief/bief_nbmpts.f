!> @brief SAME AS BIEF_NBPTS,
!!        BUT GIVES THE MAXIMUM ALLOWED NUMBER
!!        IN CASE OF ADAPTIVE MESH.
!!
!! @param[in]     IELM TYPE OF ELEMENT
!! @param[in]     MESH MESH STRUCTURE
      INTEGER FUNCTION BIEF_NBMPTS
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
 201    FORMAT(1X,'BIEF_NBMPTS: WRONG ARGUMENT: ',1I6)
        CALL PLANTE(1)
        STOP
      ENDIF
!
      BIEF_NBMPTS = MESH%NDS(IELM,5)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
