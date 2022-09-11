!                   ************************
                    MODULE DECLARATIONS_HALO
!                   ************************
!
!***********************************************************************
! BIEF
!***********************************************************************
!
      IMPLICIT NONE
!----------------------------------------------------------------------
!
      INTEGER EL_LIST2_MAX
!
      INTEGER, DIMENSION(:,:), ALLOCATABLE :: EL_LIST2
      INTEGER, DIMENSION(:,:), ALLOCATABLE :: EL_LIST3
      INTEGER, DIMENSION(:,:), ALLOCATABLE :: COUNT_LIST2
      INTEGER, DIMENSION(:,:), ALLOCATABLE :: COUNT_LIST3
      INTEGER, DIMENSION(:,:), ALLOCATABLE :: PAIRS
      INTEGER, DIMENSION(:), ALLOCATABLE :: RECV_REQ1
      INTEGER, DIMENSION(:), ALLOCATABLE :: SEND_REQ1
!
      DOUBLE PRECISION, DIMENSION(:), ALLOCATABLE :: X1_LIST
      DOUBLE PRECISION, DIMENSION(:), ALLOCATABLE :: X2_LIST
      DOUBLE PRECISION, DIMENSION(:), ALLOCATABLE :: X3_LIST
      DOUBLE PRECISION, DIMENSION(:), ALLOCATABLE :: Y1_LIST
      DOUBLE PRECISION, DIMENSION(:), ALLOCATABLE :: Y2_LIST
      DOUBLE PRECISION, DIMENSION(:), ALLOCATABLE :: Y3_LIST
!
      DOUBLE PRECISION, DIMENSION(:,:), ALLOCATABLE :: FC1_LIST
      DOUBLE PRECISION, DIMENSION(:,:), ALLOCATABLE :: FC2_LIST
      DOUBLE PRECISION, DIMENSION(:,:), ALLOCATABLE :: FC3_LIST
!
      DOUBLE PRECISION, DIMENSION(:,:), ALLOCATABLE :: VECTOR_RECEIVE
      DOUBLE PRECISION, DIMENSION(:,:), ALLOCATABLE :: VECTOR_SEND
!
      SAVE
!
!-----------------------------------------------------------------------
!
      END MODULE DECLARATIONS_HALO
