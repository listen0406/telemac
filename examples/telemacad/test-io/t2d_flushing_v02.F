!                    ***************************
                     SUBROUTINE AD_GET_TELEMAC2D
!                    ***************************
!
     &(IVAR,ADOBJ)
!
!***********************************************************************
! TELEMAC2D   V7P2
!***********************************************************************
!
!brief    ASSOCIATE THE ARRAY ADOBJ%R TO THE APPROPRIATE
!         DIFFERENTED VARIBALE.
!
!history  S.E.BOURBAN (HRW)
!+        20/06/2016
!+        V7P2
!+   First version for gradients
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| IVAR       |-->| ONE SPECIFIC DIFERENTIABLE VARIABLE
!| ADOBJ      |<->| MOST LIKELY ONE OF THE VARSOR%ADR(I_ADVAR)%P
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
      TYPE(BIEF_OBJ)  , INTENT(INOUT) :: ADOBJ
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      SELECT CASE (IVAR)
#if defined( NAGFOR )
#  if defined COMPAD_DCO_T1S || COMPAD_DCO1_T1S
!###> SEB @ HRW: JUST TESTING IO OF DIFFERENTIATED VARIABLES
      CASE(1)
        CALL DCO_T1S_GET( T%ADR(1)%P%R, ADOBJ%R, 1 )
!        ADOBJ%R => T%ADR(1)%P%R
      CASE(2)
        CALL DCO_T1S_GET( U%R, ADOBJ%R, 1 )
!        ADOBJ%R => U%R
      CASE(3)
        CALL DCO_T1S_GET( V%R, ADOBJ%R, 1 )
!        ADOBJ%R => V%R
!###< SEB @ HRW
#  endif
#endif
      CASE DEFAULT
        IF(LNG.EQ.1) THEN
          WRITE(LU,*) 'ERREUR : IDENTIFIANT DIFFERENTIE INCONNU ',IVAR
          WRITE(LU,*) '  LA ROUTINE AD_GET_TELEMAC2D OU LE NOMBRE DE'
          WRITE(LU,*) '  VARIABLES DIFFERENCIEES SONT A METTRE A JOUR'
          WRITE(LU,*) '  -- OU BIEN LA CONFIGURATION NE S''APPLIQUE PAS'
          WRITE(LU,*) '  A LA DIFFERENTIATION ALGORITHMIQUE.'
        ELSEIF(LNG.EQ.2) THEN
          WRITE(LU,*) 'ERROR: UNKNOWN DIFFERENTIATED VARIABLE ',IVAR
          WRITE(LU,*) '  UPDATE EITHER SUBROUTINE AD_GET_TELEMAC2D'
          WRITE(LU,*) '  OR THE NUMBER OF DIFERENTIATED  VARIABLES'
          WRITE(LU,*) '  -- OR ALGORITHMIC DIFFERENTIATION MIGHT NOT BE'
          WRITE(LU,*) '  CONFIGURED.'
        ENDIF
        CALL PLANTE(1)
        STOP
      END SELECT
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE AD_GET_TELEMAC2D
!
!                   ******************************
                    SUBROUTINE AD_SET_TELEMAC2D2
!                   ******************************
!
     &(IVAR,ADOBJ)
!
!***********************************************************************
! TELEMAC2D   V7P2
!***********************************************************************
!
!brief    ASSOCIATE THE ARRAY ADOBJ%R TO THE APPROPRIATE
!         DIFFERENTED VARIBALE.
!
!history  S.E.BOURBAN (HRW)
!+        20/06/2016
!+        V7P2
!+   First version for gradients
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| IVAR       |-->| ONE SPECIFIC DIFERENTIABLE VARIABLE
!| ADOBJ      |<->| MOST LIKELY ONE OF THE VARSOR%ADR(I_ADVAR)%P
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
      TYPE(BIEF_OBJ)  , INTENT(INOUT) :: ADOBJ
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: IPOIN
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      SELECT CASE (IVAR)
#if defined( NAGFOR )
#  if defined COMPAD_DCO_T1S || COMPAD_DCO1_T1S
!###> SEB @ HRW: JUST TESTING IO OF DIFFERENTIATED VARIABLES
      CASE(1)
        CALL DCO_T1S_SET( T%ADR(1)%P%R, ADOBJ%R, 1 )
        WRITE(LU,*) ' DCO_T1S_SET ', IVAR
!        DO IPOIN = 1,NPOIN
!          T%ADR(1)%P%R(IPOIN) = ADOBJ%R(IPOIN)
!        ENDDO
      CASE(2)
        CALL DCO_T1S_SET( U%R, ADOBJ%R, 1 )
        WRITE(LU,*) ' DCO_T1S_SET ', IVAR
!        DO IPOIN = 1,NPOIN
!          U%R(IPOIN) = ADOBJ%R(IPOIN)
!        ENDDO
      CASE(3)
        CALL DCO_T1S_SET( V%R, ADOBJ%R, 1 )
        WRITE(LU,*) ' DCO_T1S_SET ', IVAR
!        DO IPOIN = 1,NPOIN
!          V%R(IPOIN) = ADOBJ%R(IPOIN)
!        ENDDO
!###< SEB @ HRW
#  endif
#endif
      CASE DEFAULT
        IF(LNG.EQ.1) THEN
          WRITE(LU,*) 'ERREUR : IDENTIFIANT DIFFERENTIE INCONNU ',IVAR
          WRITE(LU,*) '  LA ROUTINE AD_SET_TELEMAC2D OU LE NOMBRE DE'
          WRITE(LU,*) '  VARIABLES DIFFERENCIEES SONT A METTRE A JOUR'
          WRITE(LU,*) '  -- OU BIEN LA CONFIGURATION NE S''APPLIQUE PAS'
          WRITE(LU,*) '  A LA DIFFERENTIATION ALGORITHMIQUE.'
        ELSEIF(LNG.EQ.2) THEN
          WRITE(LU,*) 'ERROR: UNKNOWN DIFFERENTIATED VARIABLE ',IVAR
          WRITE(LU,*) '  UPDATE EITHER SUBROUTINE AD_SET_TELEMAC2D'
          WRITE(LU,*) '  OR THE NUMBER OF DIFERENTIATED  VARIABLES'
          WRITE(LU,*) '  -- OR ALGORITHMIC DIFFERENTIATION MIGHT NOT BE'
          WRITE(LU,*) '  CONFIGURED.'
        ENDIF
        CALL PLANTE(1)
        STOP
      END SELECT
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE AD_SET_TELEMAC2D2

