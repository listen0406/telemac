!> @brief TRANSFORMS A 4-MATRIX SYSTEM INTO A SINGLE BLOCK.
!!
!! @param[in]     NPOIN   NUMBER OF POINTS
!! @param[in]     NSEG    NUMBER OF SEGMENTS
!! @param[in]     DAB1    MATRIX DIAGONAL IN THE ORIGINAL SYSTEM
!! @param[in]     DAB2    MATRIX DIAGONAL IN THE ORIGINAL SYSTEM
!! @param[in]     DAB3    MATRIX DIAGONAL IN THE ORIGINAL SYSTEM
!! @param[in]     DAB4    MATRIX DIAGONAL IN THE ORIGINAL SYSTEM
!! @param[in]     XAB1    OFF-DIAGONAL TERMS IN ORIGINAL SYSTEM
!! @param[in]     XAB2    OFF-DIAGONAL TERMS IN ORIGINAL SYSTEM
!! @param[in]     XAB3    OFF-DIAGONAL TERMS IN ORIGINAL SYSTEM
!! @param[in]     XAB4    OFF-DIAGONAL TERMS IN ORIGINAL SYSTEM
!! @param[in]     NPBLK   RANK OF FINAL BLOCK MATRIX
!! @param[in]     NSEGBLK NUMBER OF SEGMENTS IN FINAL BLOCK
!! @param[in,out] DA      RESULTING MATRIX DIAGONAL
!! @param[in,out] XA      RESULTING OFF-DIAGONAL TERMS OF MATRIX
!! @param[in]     TYPEXT1 TYPE OF MATRIX STORAGE : BLOCK 1
!! @param[in]     TYPEXT2 TYPE OF MATRIX STORAGE : BLOCK 2
!! @param[in]     TYPEXT3 TYPE OF MATRIX STORAGE : BLOCK 3
!! @param[in]     TYPEXT4 TYPE OF MATRIX STORAGE : BLOCK 4
      SUBROUTINE SD_FABSG4
     &(NPOIN,NSEG,DAB1,DAB2,DAB3,DAB4,XAB1,XAB2,XAB3,XAB4,
     & NPBLK,NSEGBLK,DA,XA,TYPEXT1,TYPEXT2,TYPEXT3,TYPEXT4)
!
!      USE BIEF, EX_SD_FABSG4 => SD_FABSG4
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NSEGBLK,NPBLK,NSEG,NPOIN
      DOUBLE PRECISION, INTENT(IN)    :: XAB1(*),XAB2(*)
      DOUBLE PRECISION, INTENT(IN)    :: XAB3(*),XAB4(*)
      DOUBLE PRECISION, INTENT(IN)    :: DAB1(NPOIN),DAB2(NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: DAB3(NPOIN),DAB4(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: XA(2*NSEGBLK),DA(NPBLK)
      CHARACTER(LEN=1), INTENT(IN)    :: TYPEXT1,TYPEXT2
      CHARACTER(LEN=1), INTENT(IN)    :: TYPEXT3,TYPEXT4
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,ISEG,JSEG
!
!----------------------------------------------
!     INFO :      NPBLK   = NPOIN*NBLOC
!                 NSEGBLK = NSEG*4 + 2*NPOIN
!----------------------------------------------
!
!
!
!-------------------
! 1.  BLOCK DIAGONAL
!-------------------
!
      DO I=1,NPOIN
        DA(I) = DAB1(I)
        DA(I+NPOIN) = DAB4(I)
      ENDDO
!
!---------------------------
! 2.   EXTRADIAGONAL TERMS
!---------------------------
!
!
!     BLOCK 1
!     ------
!
      JSEG=0
!
      IF(TYPEXT1.EQ.'S') THEN
!
        DO ISEG=1,NSEG
          JSEG=JSEG+1
          XA(JSEG)        =XAB1(ISEG)
          XA(JSEG+NSEGBLK)=XAB1(ISEG)
        ENDDO
!
      ELSEIF(TYPEXT1.EQ.'Q') THEN
!
        DO ISEG=1,NSEG
          JSEG=JSEG+1
          XA(JSEG)        =XAB1(ISEG)
          XA(JSEG+NSEGBLK)=XAB1(ISEG+NSEG)
        ENDDO

      ELSE
!
        WRITE(LU,*) 'SD_FABSG4: UNEXPECTED CASE'
        WRITE(LU,*) 'TYPEXT1=',TYPEXT1
        CALL PLANTE(1)
        STOP
!
      ENDIF
!
!     BLOCKS 2 AND 3 (EXTRA-DIAG)
!     ------------------------
      DO I=1,NPOIN
        JSEG=JSEG+1
        XA(JSEG)        =DAB2(I)
        XA(JSEG+NSEGBLK)=DAB3(I)
      ENDDO
!
      IF(TYPEXT2.EQ.'S'.AND.TYPEXT3.EQ.'S') THEN
!
        DO ISEG=1,NSEG
          JSEG=JSEG+1
          XA(JSEG)        =XAB2(ISEG)
          XA(JSEG+NSEGBLK)=XAB3(ISEG)
          JSEG=JSEG+1
          XA(JSEG)        =XAB2(ISEG)
          XA(JSEG+NSEGBLK)=XAB3(ISEG)
        ENDDO
!
      ELSEIF(TYPEXT2.EQ.'Q'.AND.TYPEXT3.EQ.'Q') THEN
!
        DO ISEG=1,NSEG
          JSEG=JSEG+1
          XA(JSEG)        =XAB2(ISEG)
          XA(JSEG+NSEGBLK)=XAB3(ISEG+NSEG)
          JSEG=JSEG+1
          XA(JSEG)        =XAB2(ISEG+NSEG)
          XA(JSEG+NSEGBLK)=XAB3(ISEG)
        ENDDO
!
      ELSE
!
        WRITE(LU,*) 'SD_FABSG4: UNEXPECTED CASE'
        WRITE(LU,*) 'TYPEXT2=',TYPEXT2,' TYPEXT3=',TYPEXT3
        CALL PLANTE(1)
        STOP
!
      ENDIF
!
!     BLOCK 4 (EXTRA)
!     --------------
!
      IF(TYPEXT4.EQ.'S') THEN
!
        DO ISEG=1,NSEG
          JSEG=JSEG+1
          XA(JSEG)        =XAB4(ISEG)
          XA(JSEG+NSEGBLK)=XAB4(ISEG)
        ENDDO
!
      ELSEIF(TYPEXT4.EQ.'Q') THEN
!
        DO ISEG=1,NSEG
          JSEG=JSEG+1
          XA(JSEG)        =XAB4(ISEG)
          XA(JSEG+NSEGBLK)=XAB4(ISEG+NSEG)
        ENDDO
!
      ELSE
!
        WRITE(LU,*) 'SD_FABSG4: UNEXPECTED CASE'
        WRITE(LU,*) 'TYPEXT4=',TYPEXT4
        CALL PLANTE(1)
        STOP
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
