!> @brief
!!        Count the actual number of nodes in the ADCIRC file
!!
!! @param[in,out] NPOIN1 Actual number of nodes in the mesh
!!                       (npoin is the max node index because supertab
!!                       keeps holes in its node numbering
!! @param[in,out] TYPELE Element types
!! @param[in,out] NSFOND
!! @param[in,out] IHAUT
!! @param[in]     NGEO   Index refering to the mesh generator file
!! @param[in,out] TITRE
      SUBROUTINE INIADC
     &(NPOIN1,TYPELE,NSFOND,IHAUT,NGEO,TITRE)
!
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_STBTEL, ONLY: NELEM,MESH,NDP,NPOIN
      IMPLICIT NONE
!
      INTEGER, INTENT(IN) :: NGEO
      INTEGER, INTENT(INOUT) :: NPOIN1 , NSFOND
      INTEGER, INTENT(INOUT) :: IHAUT
!
      CHARACTER(LEN=80), INTENT(INOUT) :: TITRE
      CHARACTER(LEN=11), INTENT(INOUT) :: TYPELE
!
!=======================================================================
!     INITIALISATIONS
!=======================================================================
!
      NSFOND = 2
      REWIND NGEO
!
!=======================================================================
!     LOAD THE FILE AND GO TO 5TH RECORD, SEQUENTIALLY
!=======================================================================
!
      TITRE=' '
      READ(NGEO,*) TITRE(1:24)
      READ(NGEO,*) NELEM,NPOIN
      IHAUT = 0
      NDP   = 3
      NPOIN1= NPOIN
      MESH = 3
      TYPELE = 'TRIANGLES  '
!
!-----------------------------------------------------------------------
!
      RETURN
      END
