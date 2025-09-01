!> @brief TRANSFORMS THE SEGMENTS OF A 4-MATRIX SYSTEM INTO
!!        THE SEGMENTS OF A SINGLE BLOCK.
!!
!! @param[in]     NPOIN   NUMBER OF POINTS
!! @param[in]     NSEG    NUMBER OF SEGMENTS
!! @param[in]     GLOSEGB FIRST AND SECOND POINT OF SEGMENTS
!! @param[in]     NSEGBLK NUMBER OF SEGMENTS IN THE FINAL BLOCK
!! @param[in,out] GLOSEG4 FIRST AND SECOND POINT OF SEGMENTS IN BLOCK
      SUBROUTINE SD_STRSG4
     &(NPOIN,NSEG,GLOSEGB,NSEGBLK,GLOSEG4)
!
      USE BIEF, EX_SD_STRSG4 => SD_STRSG4
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)    :: NSEGBLK,NSEG,NPOIN
      INTEGER, INTENT(IN)    :: GLOSEGB(NSEG,2)
      INTEGER, INTENT(INOUT) :: GLOSEG4(2*NSEGBLK)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,ISEG,JSEG
!
!----------------------------------------------
!     INFO :     NSEGBLK=NSEG*4 +   NPOIN !!!!
!----------------------------------------------
!
!     MATRIX ASSEMBLES TOTAL BLOCKS:
!
!----------------------------------------------
!
      JSEG=0
!
!     BLOCK 1 (EXTRA-DIAGONAL TERMS)
!     ------------------------------
!
      DO ISEG=1,NSEG
        JSEG=JSEG+1
        GLOSEG4(JSEG)= GLOSEGB(ISEG,1)
        GLOSEG4(JSEG+NSEGBLK)= GLOSEGB(ISEG,2)
      ENDDO
!
!     BLOCKS 2 AND 3 (PREVIOUSLY DIAGONAL TERMS)
!     ------------------------------------------
!
      DO I=1,NPOIN
        JSEG=JSEG+1
        GLOSEG4(JSEG)= I
        GLOSEG4(JSEG+NSEGBLK)= I+NPOIN
      ENDDO
!
!     BLOCKS 2 AND 3 (EXTRA-DIAGONAL TERMS)
!     -------------------------------------
!
      DO ISEG=1,NSEG
        JSEG=JSEG+1
        GLOSEG4(JSEG)= GLOSEGB(ISEG,1)
        GLOSEG4(JSEG+NSEGBLK)= GLOSEGB(ISEG,2)+ NPOIN
        JSEG=JSEG+1
        GLOSEG4(JSEG)= GLOSEGB(ISEG,2)
        GLOSEG4(JSEG+NSEGBLK)= GLOSEGB(ISEG,1)+ NPOIN
      ENDDO
!
!     BLOCK 4 (EXTRA-DIAGONAL TERMS)
!     ------------------------------
!
      DO ISEG=1,NSEG
        JSEG=JSEG+1
        GLOSEG4(JSEG)         = GLOSEGB(ISEG,1)+NPOIN
        GLOSEG4(JSEG+NSEGBLK) = GLOSEGB(ISEG,2)+NPOIN
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
