!> @brief CALLED BY PLANTE FROM BIEF
!!        FOR POSSIBLE SYSTEM DEPENDENT EXIT PROCEDURE
!!
!! @warning ALSO EXISTS IN THE BIEF LIBRARY
!!
!! @warning CALL TO PLANTE MUST BE FOLLOWED BY A "STOP" SO THAT
!!          THE COMPILER UNDERSTANDS THAT'S THE END
!!
!! @bug IN THE EVENT OF A COMPILATION ERROR WITH THIS SUBROUTINE
!!      ERASE THE TWO LINES MARKED CJAJ
!!
!! @param[in]     IVAL   VALEUR ENTIERE
!! @param[in]     NCSIZE NUMBER OF PROCESSORS
!! @param[in]     LNG    1: FRENCH 2: ENGLISH
!! @param[in]     LU     NUMBER OF PROCESSORS
      SUBROUTINE SPECIAL_PLANTE
     &(IVAL,NCSIZE,LNG,LU)
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: IVAL,NCSIZE,LNG,LU
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!-----------------------------------------------------------------------
!
!     THIS IS NOT STANDARD FORTRAN
!     CALL EXIT(ICODE)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
