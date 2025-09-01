!> @brief PRINTS OUT A VECTOR ON THE LISTING.
!!
!! @warning PRINTS OUT FOR REGULAR GRIDS ARE NOT IMPLEMENTED
!!
!! @param[in]     VEC   VECTOR TO BE PRINTED
!! @param[in]     NOM   NAME OF VECTOR (OR SIMPLY A COMMENT)
!! @param[in]     NPOIN NUMBER OF POINTS
      SUBROUTINE IMPVEC
     &(VEC,NOM,NPOIN)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)           :: NPOIN
      DOUBLE PRECISION, INTENT(IN)  :: VEC(NPOIN)
      CHARACTER(LEN=32), INTENT(IN) :: NOM
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IPOIN
!
!-----------------------------------------------------------------------
!
      WRITE(LU,'(//,1X,A32,//)') NOM
!
      WRITE(LU,40) (IPOIN,VEC(IPOIN),IPOIN=1,NPOIN)
40    FORMAT(7(1X,1I5,':',G13.5))
!
!-----------------------------------------------------------------------
!
      RETURN
      END
