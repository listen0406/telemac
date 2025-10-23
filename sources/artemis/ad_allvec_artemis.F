!> @brief ASSOCIATE THE PRINOUT ARRAY ADOBJ%R TO THE APPROPRIATE
!!        DIFFERENTED VARIBALE.
!!
!! @param[in]     IVAR  ONE SPECIFIC DIFERENTIABLE VARIABLE
!! @param[in,out] ADOBJ MOST LIKELY ONE OF THE VARSOR%ADR(I_ADVAR)%P
      SUBROUTINE AD_ALLVEC_ARTEMIS
     &(IVAR,ADOBJ)
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_ARTEMIS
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
!! COMPAD-DCO  BEGIN  JR2016
!! COMPAD-DCO  original code
!!#if defined COMPAD_DCO_T1S
!!      CASE(1)
!!!?        CALL DCO_T1S_GET( PHIR%R, ADOBJ%R, 1 )
!!        ADOBJ%R => PHIR%R
!!      CASE(2)
!!!?        CALL DCO_T1S_GET( PHII%R, ADOBJ%R, 1 )
!!        ADOBJ%R => PHII%R
!!      CASE(3)
!!!?        CALL DCO_T1S_GET( HHO%R, ADOBJ%R, 1 )
!!        ADOBJ%R => HHO%R
!!      CASE(4)
!!!?        CALL DCO_T1S_GET( PHAS%R, ADOBJ%R, 1 )
!!        ADOBJ%R => PHAS%R
!!      CASE(5)
!!!?        CALL DCO_T1S_GET( H%R, ADOBJ%R, 1 )
!!        ADOBJ%R => C%R
!!#endif
!!      CASE DEFAULT
!!        WRITE(LU,*) 'ERROR: UNKNOWN DIFFERENTIATED VARIABLE ',IVAR
!!        WRITE(LU,*) '  UPDATE EITHER SUBROUTINE AD_ALLVEC_ARTEMIS'
!!        WRITE(LU,*) '  OR THE NUMBER OF DIFERENTIATED  VARIABLES'
!!        WRITE(LU,*) '  -- OR ALGORITHMIC DIFFERENTIATION MIGHT NOT BE'
!!        WRITE(LU,*) '  CONFIGURED.'
!!        CALL PLANTE(1)
!!      END SELECT
!! COMPAD-DCO  END    JR2016
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE AD_ALLVEC_ARTEMIS
