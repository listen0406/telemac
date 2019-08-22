!                    *****************
                     SUBROUTINE LECSELLIM
!                    *****************
!
     &(NLIM,LIHBOR,LIUBOR,LIVBOR,HBOR,UBOR,VBOR,
     & CHBORD,NBOR,NPMAX,NPTFR,NCOLOR)
!
!***********************************************************************
! STBTEL
!***********************************************************************
!
!brief    READS THE BOUNDARY CONDITIONS FILE AND
!+                STORES IN ARRAYS THE DATA READ.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| NLIM           |-->| LOGICAL UNIT OF BOUNDARY CONDITIONS FILE
!| LIHBOR         |-->| TYPE OF BOUNDARY CONDITIONS ON DEPTH
!| LIUBOR         |-->| TYPE OF BOUNDARY CONDITIONS ON U
!| LIVBOR         |-->| TYPE OF BOUNDARY CONDITIONS ON V
!| HBOR           |<--| PRESCRIBED BOUNDARY CONDITION ON DEPTH
!| UBOR           |<--| PRESCRIBED BOUNDARY CONDITION ON VELOCITY U
!| VBOR           |<--| PRESCRIBED BOUNDARY CONDITION ON VELOCITY V
!| CHBORD         |<--| FRICTION COEFFICIENT AT BOUNDARY
!| NBORD          |<--| BOUNDARY NUMBERING
!| NPTFR          |-->| NUMBER OF BOUNDARY POINTS
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      use declarations_stbtel, only: fformat, typ_bnd_elem
      use interface_hermes
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)    :: NLIM
      INTEGER, INTENT(IN)    :: NPMAX
      INTEGER, INTENT(INOUT) :: LIUBOR(NPMAX),LIVBOR(NPMAX)
      INTEGER, INTENT(INOUT) :: LIHBOR(NPMAX)
      INTEGER, INTENT(INOUT) :: NBOR(NPMAX)
      INTEGER, INTENT(OUT) :: NPTFR
      DOUBLE PRECISION,  INTENT(INOUT) :: UBOR(npmax,2),VBOR(npmax,2)
      DOUBLE PRECISION,  INTENT(INOUT) :: HBOR(npmax),CHBORD(npmax)
      INTEGER, INTENT(INOUT) :: NCOLOR(npmax)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: I, IERR, idum
!
      call get_bnd_npoin(fformat,nlim,typ_bnd_elem,nptfr,ierr)

      call get_bnd_value(fformat, nlim, typ_bnd_elem, nptfr, lihbor,
     &                   liubor, livbor, hbor, ubor(:,1), vbor(:,1),
     &                   chbord, .false., lihbor, hbor, hbor, hbor,
     &                   idum, ierr)
      write(lu,*) 'nptfr from lecsellim ', nptfr
      call check_call(ierr, 'lecselim:get_bnd_value')

      call get_bnd_numbering(fformat, nlim, typ_bnd_elem, nptfr,
     &                       nbor, ierr)
      call check_call(ierr, 'lecselim:get_bnd_numbering')

      DO I=1,nptfr
        ncolor(i) = i
      enddo
      ubor(:,2) = ubor(:, 1)
      vbor(:,2) = vbor(:, 1)

      END SUBROUTINE LECSELLIM
