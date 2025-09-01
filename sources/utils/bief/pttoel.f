!> @brief GOES FROM A VECTOR BY POINTS TO A VECTOR BY ELEMENTS.
!!
!! @param[in,out] XEL  SAME VECTOR DEFINED PER ELEMENT
!! @param[in]     X    VECTOR DEFINED PER POINT
!! @param[in]     MESH MESH STRUCTURE
      SUBROUTINE PTTOEL
     &(XEL,X,MESH)
!
      USE BIEF, EX_PTTOEL => PTTOEL
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!  VECTORS STRUCTURES
!
      TYPE(BIEF_OBJ), INTENT(IN)    :: X
      TYPE(BIEF_OBJ), INTENT(INOUT) :: XEL
!
!-----------------------------------------------------------------------
!
!  MESH STRUCTURE
!
      TYPE(BIEF_MESH), INTENT(IN) :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IF(X%ELM.EQ.11) THEN
!
        CALL PTEL11(XEL%R,X%R,MESH%IKLE%I,MESH%NELMAX,MESH%NELEM)
!
      ELSEIF(X%ELM.EQ.31.OR.X%ELM.EQ.51) THEN
!
        CALL PTEL31(XEL%R,X%R,MESH%IKLE%I,MESH%NELMAX,MESH%NELEM)
!
      ELSEIF(X%ELM.EQ.41) THEN
!
        CALL PTEL41(XEL%R,X%R,MESH%IKLE%I,MESH%NELMAX,MESH%NELEM)
!
      ELSE
        WRITE(LU,101) X%ELM
101   FORMAT(1X,'PTTOEL (BIEF) : IELM = ',1I6,' ELEMENT NOT AVAILABLE')
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
