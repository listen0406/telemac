!> @brief READS THE CONNECTIVITY TABLE AND NUMBERING FOR THE
!!        BOUNDARY NODES.
!!
!! @param[in]     FFORMAT
!! @param[in]     NFIC         LOGICAL UNIT FOR GEOMETRY FILE
!! @param[in]     NPOIN        NUMBER OF POINTS IN THE MESH
!! @param[in]     TYP_ELEM
!! @param[in]     NELEM        NUMBER OF ELEMENTS IN THE MESH
!! @param[in]     NDP          NUMBER OF NODES PER ELEMENT
!! @param[in]     TYP_BND_ELEM
!! @param[in]     NELEBD       NUMBER OF BOUNDARY ELEMENTS
!! @param[in,out] IKLE
!! @param[in,out] IPOBO
      SUBROUTINE READ_MESH_CONN
     &(FFORMAT,NFIC,NPOIN,TYP_ELEM,NELEM,NDP,TYP_BND_ELEM,NELEBD,IKLE,
     &  IPOBO)
!
      USE INTERFACE_HERMES
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=8), INTENT(IN) :: FFORMAT
      INTEGER, INTENT(IN)    :: NFIC,NPOIN,NELEM,NDP,TYP_ELEM
      INTEGER, INTENT(IN)    :: TYP_BND_ELEM,NELEBD
      INTEGER, INTENT(INOUT) :: IKLE(NDP*NELEM)
      INTEGER, INTENT(INOUT) :: IPOBO(NPOIN)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IERR
!
!-----------------------------------------------------------------------
!
      CALL GET_MESH_CONNECTIVITY(FFORMAT,NFIC,TYP_ELEM,IKLE,NELEM,
     &                           NDP,IERR)
      CALL CHECK_CALL(IERR,'READ_MESH_CONN:GET_MESH_CONNECTIVITY')
!
      CALL GET_BND_IPOBO(FFORMAT,NFIC,NPOIN,NELEBD,TYP_BND_ELEM,IPOBO,
     &                   IERR)
      CALL CHECK_CALL(IERR,'READ_MESH_CONN:GET_BND_IPOBO')
!
!-----------------------------------------------------------------------
!
      RETURN
      END
