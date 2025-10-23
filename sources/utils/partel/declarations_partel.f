!> @brief Defining parameters that need to be created first because they
!!        could be used by any other library.
      MODULE DECLARATIONS_PARTEL
!
      IMPLICIT NONE
!----------------------------------------------------------------------
!
!     MAXIMUM NUMBER OF HALO, IN THE PARALLEL VERSION THE NUMBER OF HALO WILL BE DIRECTLY COMPUTED
      INTEGER, PARAMETER :: NBMAXHALO=100000
!
      INTEGER, PARAMETER :: MAXNPROC = 100000 ! MAX PARTITION NUMBER [00000..99999]
      INTEGER, PARAMETER :: MAXADDCH = 10 ! MAX ADDED SUFFIX LENGTH
      INTEGER, PARAMETER :: MAXVAR = 100  ! MAX NUMBER OF VARIABLES
      ! Coordinates offset
      INTEGER X_ORIG, Y_ORIG
!
      CHARACTER(LEN=3) :: CODE = '   '
!
!-----------------------------------------------------------------------
!
      END MODULE DECLARATIONS_PARTEL
