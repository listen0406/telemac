!> @brief Write boundary conditions arrays in a given file
!!
!! @param[in]     NLIM   Logical unit of a boundary conditions file
!! @param[in,out] LIHBOR Type of boundary conditions on depth
!! @param[in,out] LIUBOR Type of boundary conditions on u
!! @param[in,out] LIVBOR Type of boundary conditions on v
!! @param[in,out] HBOR   Prescribed boundary condition on depth
!! @param[in,out] UBOR   Prescribed boundary condition on velocity u
!! @param[in,out] VBOR   Prescribed boundary condition on velocity v
!! @param[in,out] CHBORD Friction coefficient at boundary
!! @param[in,out] LITBOR Type of boundary conditions on tracer
!! @param[in,out] TBOR   Prescribed boundary condition on velocity tracer
!! @param[in,out] ATBOR  Boundary condition coefficient for tracer flux
!! @param[in,out] BTBOR  Boundary condition coefficient for tracer flux
!! @param[in,out] NBOR   Boundary numbering
!! @param[in]     NPMAX  Maximum number of points
!! @param[in]     NPTFR  Number of boundary points
      SUBROUTINE WRITESELLIM
     & (NLIM,LIHBOR,LIUBOR,LIVBOR,HBOR,UBOR,VBOR,CHBORD,LITBOR,TBOR,
     &  ATBOR,BTBOR,NBOR,NPMAX,NPTFR)
!
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_STBTEL, ONLY: OUT_FORMAT, TYP_BND_ELEM
!
      IMPLICIT NONE
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)    :: NLIM
      INTEGER, INTENT(IN)    :: NPTFR
      INTEGER, INTENT(IN)    :: NPMAX
      INTEGER, INTENT(INOUT) :: LIUBOR(NPMAX)
      INTEGER, INTENT(INOUT) :: LIVBOR(NPMAX)
      INTEGER, INTENT(INOUT) :: LIHBOR(NPMAX)
      INTEGER, INTENT(INOUT) :: LITBOR(NPMAX)
      INTEGER, INTENT(INOUT) :: NBOR(NPMAX)
      DOUBLE PRECISION,  INTENT(INOUT) :: UBOR(NPMAX)
      DOUBLE PRECISION,  INTENT(INOUT) :: VBOR(NPMAX)
      DOUBLE PRECISION,  INTENT(INOUT) :: HBOR(NPMAX)
      DOUBLE PRECISION,  INTENT(INOUT) :: CHBORD(NPMAX)
      DOUBLE PRECISION,  INTENT(INOUT) :: TBOR(NPMAX)
      DOUBLE PRECISION,  INTENT(INOUT) :: ATBOR(NPMAX)
      DOUBLE PRECISION,  INTENT(INOUT) :: BTBOR(NPMAX)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I, IERR
      INTEGER, ALLOCATABLE :: NCOLOR(:)

      ALLOCATE(NCOLOR(NPTFR))
      DO I=1,NPTFR
        NCOLOR(I) = I
      ENDDO
!
      CALL SET_BND(OUT_FORMAT, NLIM, TYP_BND_ELEM, NPTFR, 1, NBOR,
     &             NPTFR, LIHBOR, LIUBOR, LIVBOR, HBOR, UBOR, VBOR,
     &             CHBORD, LITBOR, TBOR, ATBOR, BTBOR, NCOLOR, IERR)
      CALL CHECK_CALL(IERR, 'WRITESELLIM:SET_BND')

      DEALLOCATE(NCOLOR)
!
      END SUBROUTINE
