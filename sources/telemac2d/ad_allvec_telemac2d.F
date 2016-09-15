!                   ******************************
                    SUBROUTINE AD_ALLVEC_TELEMAC2D
!                   ******************************
!
     &(IVAR,OBJ)
!
!***********************************************************************
! TELEMAC2D   V7P2
!***********************************************************************
!
!brief    ASSOCIATE THE ARRAY OBJ%R TO THE APPROPRIATE
!         DIFFERENTED VARIBALE.
!
!history  S.E.BOURBAN (HRW)
!+        20/06/2016
!+        V7P2
!+   First version for gradients
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| IVAR       |-->| ONE SPECIFIC DIFERENTIABLE VARIABLE
!| OBJ        |<->| MOST LIKELY ONE OF THE VARSOR%ADR(I_ADVAR)%P
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC2D
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: IVAR
      TYPE(BIEF_OBJ)  , INTENT(INOUT) :: OBJ
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      SELECT CASE (IVAR)
      CASE(1)
!?        CALL DCO_T1S_GET( H%R, OBJ%R, 1 )
        OBJ%R => H%R
      CASE(2)
!?        CALL DCO_T1S_GET( H%R, OBJ%R, 1 )
        OBJ%R => ZF%R
#ifdef COMPAD
      CASE(3)
        WRITE(LU,*) 'HERE'
        CALL PLANTE(1)
        STOP
!?        CALL DCO_T1S_GET( H%R, OBJ%R, 1 )
!        OBJ%R => H%R%val
      CASE(4)
!?        CALL DCO_T1S_GET( H%R, OBJ%R, 1 )
!        OBJ%R => H%R%val
      CASE(5)
!?        CALL DCO_T1S_GET( H%R, OBJ%R, 1 )
!        OBJ%R => H%R%val
#endif
      CASE DEFAULT
        IF(LNG.EQ.1) THEN
          WRITE(LU,*) 'ERREUR : IDENTIFIANT DIFFERENTIE INCONNU ',IVAR
          WRITE(LU,*) 'LA ROUTINE AD_ALLVEC_TELEMAC2D DOIT ETRE A JOUR'
        ELSEIF(LNG.EQ.2) THEN
          WRITE(LU,*) 'ERROR: UNKNOWN DIFFERENTIATED VARIABLE ',IVAR
          WRITE(LU,*) 'SUBROUTINE AD_ALLVEC_TELEMAC2D SHOULD BE UPDATED'
        ENDIF
        CALL PLANTE(1)
      END SELECT
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE AD_ALLVEC_TELEMAC2D
