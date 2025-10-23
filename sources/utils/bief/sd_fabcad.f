!> @brief BUILDS A COMPACT STORAGE
!!        (INX,IPX) STRUCTURE WITH THE DIAGONAL
!!        VIA (IN,IP) = (XADJ, ADJNCY) OF EXTRADIAGONAL TERMS
!!        AND THE SEGMENT STORAGE (ISEGIP, XA, DA).
!!
!! @note INSPIRED FROM PACKAGE CMLIB3 - YALE UNIVERSITE-YSMP
!!
!! @param[in]     NPBLK   SIZE OF MATRIX DIAGONAL
!! @param[in]     NSEGBLK NUMBER OF SEGMENTS IN ORIGINAL MATRIX
!! @param[in]     IN      STRUCTURE WITHOUT THE DIAGONAL
!! @param[in]     IP      STRUCTURE WITHOUT THE DIAGONAL
!! @param[in]     ISEGIP  INVERSE TABLE OF CONNECTIVITY: POINT ---> SEGMENT
!! @param[in,out] INDTRI  INTEGER WORKING STORAGE
!! @param[in,out] ISTRI   INTEGER WORKING STORAGE
!! @param[in,out] INX     STRUCTURE WITH THE DIAGONAL
!! @param[in,out] IPX     STRUCTURE WITH THE DIAGONAL
!! @param[in,out] ACTRI   REAL WORKING STORAGE
!! @param[in]     XA1     OFF-DIAGONAL TERM OF MATRIX A
!! @param[in]     XA2     OFF-DIAGONAL TERM OF MATRIX A
!! @param[in]     DA      MATRIX DIAGONAL COEFFICIENTS
!! @param[in,out] AC      COMPACT STORED MATRIX WITH DIAGONAL
      SUBROUTINE SD_FABCAD
     &(NPBLK,NSEGBLK,IN,IP,ISEGIP,
     & INDTRI,ISTRI,INX,IPX,ACTRI,XA1,XA2,DA,AC)
!
      USE BIEF, EX_SD_FABCAD => SD_FABCAD
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NPBLK,NSEGBLK
      INTEGER, INTENT(IN)             :: IN(NPBLK+1),IP(NSEGBLK*2)
      INTEGER, INTENT(IN)             :: ISEGIP(NSEGBLK*2)
      INTEGER, INTENT(INOUT)          :: INDTRI(NPBLK)
      INTEGER, INTENT(INOUT)          :: ISTRI(NPBLK)
      INTEGER, INTENT(INOUT)          :: INX(NPBLK+1)
      INTEGER, INTENT(INOUT)          :: IPX(NSEGBLK*2+NPBLK)
      DOUBLE PRECISION, INTENT(INOUT) :: ACTRI(NPBLK)
      DOUBLE PRECISION, INTENT(IN)    :: XA1(NSEGBLK),XA2(NSEGBLK)
      DOUBLE PRECISION, INTENT(IN)    :: DA(NPBLK)
      DOUBLE PRECISION, INTENT(INOUT) :: AC(NSEGBLK*2+NPBLK)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,J,J1,J2,JN,ISEG,ND
!
!-----------------------------------------------------------------------
!
!---> COMPACT STORAGE WITH THE DIAGONAL ADDED : (XADJ, ADJNCY) = (INX,IPX)
!
      DO I = 1, NPBLK+1
        INX(I) = IN(I)+I-1
      ENDDO
!
!     J2 WILL BE THE ADDRESS IN AC
      J2=0
      DO I = 1, NPBLK
        IPX(INX(I)) = I
!       DIAGONAL AS FIRST COEFFICIENT OF THE LIST
        J2=J2+1
!       NOTE: HERE J2=INX(I)
        AC(INX(I)) = DA(I)
!       LOOP ON MATRIX COEFFICIENTS OF POINT I
!       EXCLUDING DIAGONAL TERMS AT ADDRESS INX(I)
        DO J1 = INX(I)+1, INX(I+1)-1
!         BACK TO ADDRESS WITHOUT THE DIAGONAL
          JN = J1-I
          J = IP(JN)
          J2=J2+1
          ISEG = ISEGIP(JN)
          IPX(J2) = J
          IF(ISEG.LT.0) THEN
            AC(J2) = XA1(-ISEG)
          ELSEIF(ISEG.GT.0) THEN
            AC(J2) = XA2(ISEG)
          ENDIF
        ENDDO
      ENDDO
      DO I = 1, NPBLK
        ND = INX(I+1)-INX(I)
        DO J = 1,ND
          ISTRI(J) = IPX(INX(I)+J-1)
          ACTRI(J) = AC(INX(I)+J-1)
        ENDDO
        CALL SD_STRTRI(ISTRI,ND,INDTRI)
        DO J = 1,ND
          J1 = INDTRI(J)
          IPX(INX(I)+J-1) = ISTRI(J1)
          AC(INX(I)+J-1) = ACTRI(J1)
        ENDDO
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
