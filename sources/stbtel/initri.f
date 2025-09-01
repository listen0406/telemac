!> @brief Count the actual number of nodes and elemnts of a
!!        TRIGRID file
!!
!! @param[in,out] NPOIN1 Actual number of nodes in the mesh
!!                       (npoin is the max node index because supertab
!!                       keeps holes in its node numbering
!! @param[in,out] TYPELE Element types
!! @param[in]     NGEO   Index refering to the mesh generator file
!! @param[in]     NFO1   Index refering to the triangle trigrid file
      SUBROUTINE INITRI
     &( NPOIN1,TYPELE,NGEO,NFO1)
!
      USE DECLARATIONS_STBTEL, ONLY: NELEM,MESH,NDP,NPOIN
      IMPLICIT NONE
!
      INTEGER, INTENT(IN) :: NGEO, NFO1
      INTEGER, INTENT(INOUT) :: NPOIN1
      CHARACTER(LEN=*), INTENT(INOUT) :: TYPELE
!
      CHARACTER(LEN=1)   ZDUMMY
!
      REWIND (NGEO)
      REWIND (NFO1)
      READ (NGEO,*) NPOIN1
      NPOIN = NPOIN1
      NELEM = 0
 1    CONTINUE
        READ (NFO1, '(A1)', END=9000) ZDUMMY
        NELEM = NELEM + 1
      GOTO 1
!
 9000 CONTINUE
      TYPELE = 'TRIANGLES  '
      NDP = 3
      MESH = 3
!
      RETURN
      END
