!> @brief COMPLETES THE ARRAY IFAC FOR QUADRATIC POINTS
!!        AT THE INTERFACE BETWEEN 2 SUBDOMAINS.
!!
!! @param[in]     ELTSEG GIVES THE SEGMENT NUMBER OF EDGES OF ELEMENTS
!! @param[in]     ORISEG ORIENTATION OF SEGMENTS (1 OR 2)
!! @param[in]     IFABOR -2 MEANS INTERFACE WITH ANOTHER SUB-DOMAIN
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NPOIN  NUMBER OF POINTS
!! @param[in,out] IFAC
      SUBROUTINE COMP_FAC
     &(ELTSEG,ORISEG,IFABOR,NELEM,NPOIN,IFAC)
!
      USE BIEF, EX_COMP_FAC => COMP_FAC
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)    :: NELEM,NPOIN
      INTEGER, INTENT(IN)    :: IFABOR(NELEM,3),ELTSEG(NELEM,3)
      INTEGER, INTENT(IN)    :: ORISEG(NELEM,3)
      TYPE(BIEF_OBJ), INTENT(INOUT) :: IFAC
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM
!
!-----------------------------------------------------------------------
!
      DO IELEM=1,NELEM
!
!       ALL INITIALISED WITH 1
!
        IFAC%I(NPOIN+ELTSEG(IELEM,1))=1
        IFAC%I(NPOIN+ELTSEG(IELEM,2))=1
        IFAC%I(NPOIN+ELTSEG(IELEM,3))=1
!
!       ON PARALLEL INTERFACES, SEGMENTS WITH ORISEG=2 ARE SET TO 0
!       THE SEGMENT ON THE OTHER SIDE WILL HAVE 1
!
        IF(IFABOR(IELEM,1).EQ.-2.AND.ORISEG(IELEM,1).EQ.2) THEN
          IFAC%I(NPOIN+ELTSEG(IELEM,1))=0
        ENDIF
        IF(IFABOR(IELEM,2).EQ.-2.AND.ORISEG(IELEM,2).EQ.2) THEN
          IFAC%I(NPOIN+ELTSEG(IELEM,2))=0
        ENDIF
        IF(IFABOR(IELEM,3).EQ.-2.AND.ORISEG(IELEM,3).EQ.2) THEN
          IFAC%I(NPOIN+ELTSEG(IELEM,3))=0
        ENDIF
!
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
