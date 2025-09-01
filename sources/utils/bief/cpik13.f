!> @brief EXTENDS THE CONNECTIVITY TABLE.
!!        CASE OF AN EXTENSION TO QUADRATIC ELEMENTS.
!!
!! @param[in,out] IKLE   CONNECTIVITY TABLE
!! @param[in,out] IKLBOR CONNECTIVITY TABLE OF BOUNDARY ELEMENTS
!! @param[in]     ELTSEG SEGMENTS NUMBERS IN EVERY ELEMENT
!! @param[in,out] NBOR   GLOBAL NUMBERS OF BOUNDARY POINTS
!! @param[in]     NELBOR BOUNDARY ELEMENT THAT CONTAINS SEGMENT K
!! @param[in]     NULONE LOCAL NUMBER OF K IN ELEMENT NELBOR
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
!! @param[in]     NPOIN  NUMBER OF POINTS IN THE MESH
!! @param[in]     NPTFR  NUMBER OF BOUNDARY POINTS
!! @param[in]     NELEB  NUMBER OF BOUNDARY SEGMENTS
!! @param[in]     NELEBX MAXIMUM NUMBER OF BOUNDARY SEGMENTS
      SUBROUTINE CPIK13
     &(IKLE,IKLBOR,ELTSEG,NBOR,NELBOR,NULONE,NELEM,NELMAX,NPOIN,NPTFR,
     & NELEB,NELEBX)
!
      USE BIEF, ONLY : NCSIZE
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)    :: NELEM,NELMAX,NPOIN,NPTFR,NELEB,NELEBX
      INTEGER, INTENT(IN)    :: ELTSEG(NELMAX,3)
      INTEGER, INTENT(IN)    :: NELBOR(NELEBX),NULONE(NELEBX)
      INTEGER, INTENT(INOUT) :: IKLE(NELMAX,6),IKLBOR(NELEBX,3),NBOR(*)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM,K,IELEB
!
!-----------------------------------------------------------------------
!
!     CONNECTIVITY TABLE OF QUADRATIC GLOBAL POINTS
!
      DO IELEM = 1 , NELEM
!
!       NUMBER=NPOIN+NUMBER OF THE SEGMENT CONTAINING THE POINT
!
        IKLE(IELEM,4) = NPOIN + ELTSEG(IELEM,1)
        IKLE(IELEM,5) = NPOIN + ELTSEG(IELEM,2)
        IKLE(IELEM,6) = NPOIN + ELTSEG(IELEM,3)
!
      ENDDO
!
!-----------------------------------------------------------------------
!
!     CONNECTIVITY TABLE OF QUADRATIC BOUNDARY POINTS
!     GLOBAL NUMBERS OF BOUNDARY QUADRATIC POINTS
!
      DO IELEB=1,NELEB
        K=IKLBOR(IELEB,1)
!       WE DECIDE HERE THE BOUNDARY NUMBERING OF QUADRATIC POINTS
        IKLBOR(IELEB,3)=K+NPTFR
        IELEM=NELBOR(IELEB)
        NBOR(IKLBOR(IELEB,3))=IKLE(IELEM,NULONE(IELEB)+3)
      ENDDO
!
!-----------------------------------------------------------------------
!
!     SECURITY CHECK IN SCALAR MODE
!
      IF(NCSIZE.LE.1) THEN
        DO IELEB=1,NELEB
          K=IKLBOR(IELEB,1)
          IF(NBOR(IKLBOR(IELEB,3)).NE.K+NPOIN) THEN
            WRITE(LU,*) 'CPIK13: PROBLEM OF NUMBERING FOR K=',K
            CALL PLANTE(1)
            STOP
          ENDIF
        ENDDO
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
