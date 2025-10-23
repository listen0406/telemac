!> @brief COMPUTES THE DENSITY ACCORDING TO SALINITY.
!!
!! @param[in,out] RO    WATER DENSITY
!! @param[in]     S     BLOCK OF TRACERS
!! @param[in]     ROEAU WATER DENSITY AT AVERAGE TEMPERATURE
!!                      WHEN SALINITY IS ZERO
      SUBROUTINE VALRO
     &(RO,S,ROEAU)
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ), INTENT(IN)    :: S
      TYPE(BIEF_OBJ), INTENT(INOUT) :: RO
      DOUBLE PRECISION, INTENT(IN)  :: ROEAU
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     BEWARE: IT IS ASSUMED HERE THAT SALINITY IS THE FIRST TRACER
!
      CALL OS( 'X=CY    ' , X=RO , Y=S%ADR(1)%P , C=0.749979D0 )
      CALL OS( 'X=X+C   ' , X=RO , C=ROEAU      )
!
!-----------------------------------------------------------------------
!
      RETURN
      END
