!> @brief IDENTIFIES TIDAL FLATS.
!!        DRYING ELEMENT : TETA = 0,
!!        NORMAL ELEMENT : TETA = 1.
!!        THE CRITERION FOR DRYING ELEMENTS IS THAT OF
!!        J.-M. JANIN : BOTTOM ELEVATION OF A POINT IN AN
!!        ELEMENT BEING HIGHER THAN THE FREE SURFACE
!!        ELEVATION OF ANOTHER.
!!
!! @param[in,out] TETA STATES IF AN ELEMENT IS DRY OR NOT
!! @param[in]     SL   FREE SURFACE
!! @param[in]     ZF   BOTTOM ELEVATION
!! @param[in]     MESH MESH STRUCTURE
      SUBROUTINE DECVRT
     &(TETA,SL,ZF,MESH)
!
      USE BIEF, EX_DECVRT => DECVRT
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ) , INTENT(INOUT) :: TETA
      TYPE(BIEF_OBJ) , INTENT(IN)    :: SL,ZF
      TYPE(BIEF_MESH), INTENT(IN)    :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER NELEM,NELMAX,IELMS,IELMZ
!
!-----------------------------------------------------------------------
!
      IELMS=SL%ELM
      IELMZ=ZF%ELM
!
!-----------------------------------------------------------------------
!
!  DEPLOYS THE MESH STRUCTURE
!
      NELEM = MESH%NELEM
      NELMAX= MESH%NELMAX
!
!-----------------------------------------------------------------------
!
      IF(IELMS.EQ.11.AND.IELMZ.EQ.11) THEN
!
        CALL DECV11(TETA%R,SL%R,ZF%R,MESH%IKLE%I,NELEM,NELMAX)
!
      ELSEIF((IELMS.EQ.21.AND.IELMZ.EQ.21).OR.
     &       (IELMS.EQ.12.AND.IELMZ.EQ.12)      ) THEN
!
        CALL DECV21(TETA%R,SL%R,ZF%R,MESH%IKLE%I,NELEM,NELMAX)
!
      ELSE
!
        WRITE(LU,11) IELMS,IELMZ
11      FORMAT(1X,'DECVRT : DISCRETIZATION NOT IMPLEMENTED:',I6,' ',I6)
        CALL PLANTE(1)
        STOP
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
