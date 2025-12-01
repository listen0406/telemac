!> @brief
!!
!! @param[in,out] CHAINE NAME OF CURRENT DIRECTORY
!! @param[in,out] NCAR   LENGTH OF CHAIN
!! @param[in]     PINIT  LOGICAL, IF YES, INITIALIZE PARALLELISM
      SUBROUTINE BIEF_INIT
     &(CHAINE,NCAR,PINIT)
!
      USE DECLARATIONS_TELEMAC
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      LOGICAL, INTENT(IN)               :: PINIT
      CHARACTER(LEN=MAXLENTMPDIR), INTENT(INOUT) :: CHAINE
      INTEGER, INTENT(INOUT)            :: NCAR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     TO RUN IN PARALLEL MODE
!
!     P_INIT (PARALLEL) RETURNS THE WORKING DIRECTORY AND ITS LENGTH
!     P_INIT (PARAVOID) RETURNS NCAR = 0 AND NCSIZE = 0
!
      IF(PINIT) CALL P_INIT(CHAINE,NCAR,IPID,NCSIZE)
!
!-----------------------------------------------------------------------
!
!     LANGUAGE AND LOGICAL UNIT FOR OUTPUTS
!
      CALL READ_CONFIG(CHAINE,NCAR)

#if defined BOGUS
      ! Bogus call so that they are added when running rescan
      CALL INPOLY
#endif
!
!-----------------------------------------------------------------------
!
      RETURN
      END
