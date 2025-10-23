!> @brief CORRECTS THE FREE SURFACE COMPUTATION BY ELEMENTS
!!        TO TAKE ACCOUNT OF THE TIDAL FLATS.
!!
!! @param[in,out] NEWSL MODIFIED FREE SURFACE, GIVEN PER ELEMENT
!! @param[in]     OLDSL ORIGINAL FREE SURFACE
!! @param[in]     ZF    BATHYMETRY
!! @param[in]     MESH  MESH STRUCTURE
      SUBROUTINE CORRSL
     &(NEWSL,OLDSL,ZF,MESH)
!
      USE BIEF, EX_CORRSL => CORRSL
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ) , INTENT(INOUT) :: NEWSL
      TYPE(BIEF_OBJ) , INTENT(IN)    :: OLDSL,ZF
      TYPE(BIEF_MESH), INTENT(IN)    :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER NELEM,NELMAX,IELM
!
!-----------------------------------------------------------------------
!
      NELEM = MESH%NELEM
      NELMAX= MESH%NELMAX
!
      IELM=OLDSL%ELM
!
!-----------------------------------------------------------------------
!
      IF(IELM.EQ.11) THEN
!
        CALL CRSL11(NEWSL%R,OLDSL%R,ZF%R,MESH%IKLE%I,NELEM,NELMAX)
!
!-----------------------------------------------------------------------
!
      ELSEIF(IELM.EQ.12) THEN
!
        CALL CRSL12(NEWSL%R,OLDSL%R,ZF%R,MESH%IKLE%I,NELEM,NELMAX)
!
!-----------------------------------------------------------------------
!
      ELSE
!
        WRITE(LU,11) IELM
11      FORMAT(1X,'CORRSL: UNKNOWN DISCRETIZATION :',I6)
        CALL PLANTE(1)
        STOP
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
