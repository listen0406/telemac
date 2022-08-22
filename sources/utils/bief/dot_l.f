!                   *****************************
                        SUBROUTINE DOT_L
!                   *****************************
!
     &(NPOIN,X,Y,PAIRBIS)
!
!***********************************************************************
! BIEF   V6P1                                   21/08/2010
!***********************************************************************
!
!brief    SCALAR PRODUCT OF VECTORS X AND Y OF SIZE NPOIN.
!
!history  J-M HERVOUET (LNH)    ; F  LEPEINTRE (LNH)
!+        18/08/94
!+        V5P1
!+
!
!history  N.DURAND (HRW), S.E.BOURBAN (HRW)
!+        13/07/2010
!+        V6P0
!+   Translation of French comments within the FORTRAN sources into
!+   English comments
!
!history  N.DURAND (HRW), S.E.BOURBAN (HRW)
!+        21/08/2010
!+        V6P0
!+   Creation of DOXYGEN tags for automated documentation and
!+   cross-referencing of the FORTRAN sources
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| NPOIN          |-->| TAILLE DE X ET Y
!| X              |-->| FIRST DOUBLE PRECISION VECTOR
!| Y              |-->| SECOND DOUBLE PRECISION VECTOR
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
      USE LIBEFT
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)          :: NPOIN
      DOUBLE PRECISION, INTENT(IN) :: X(NPOIN),Y(NPOIN)
      DOUBLE PRECISION, INTENT(OUT):: PAIRBIS(2)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
      DOUBLE PRECISION             :: ACCERR, ERR, DOT_TMP




      ! DOUBLE PRECISION             :: NX,NY,CD
      ! DOUBLE PRECISION             :: ACCERR1
      ! logical :: file_exists


!
!-----------------------------------------------------------------------
!


      
      ! ACCERR1 = 0.D0
      ! NX = 0.D0
      
      ! DO I = 1 , NPOIN
      !       CALL twoProdSum_d (abs(X(I)), abs(Y(I)), NX, NX, ERR)
      !       ACCERR1 = ACCERR1 + ERR
      ! ENDDO
      ! ! NX = SQRT(NX+ACCERR1)
      ! CD = 2*(NX+ACCERR1)
!
!
      DOT_TMP = 0.D0
      ACCERR = 0.D0
      
      DO I = 1 , NPOIN
      !   DOT = DOT + X(I)*Y(I)
        CALL twoProdSum_d (X(I), Y(I), DOT_TMP, DOT_TMP, ERR)
        ACCERR = ACCERR + ERR
      ENDDO
      ! DOT = DOT + ACCERR
      PAIRBIS(1) = DOT_TMP
      PAIRBIS(2) = ACCERR

      ! CD = CD/ABS(DOT_TMP+ACCERR)

      ! open(unit=12,file="cond_telemac.txt",position="append")
      ! open(unit=13,file="dot_telemac.txt",position="append")

      ! IF (CD.EQ.2.0) THEN
      !       INQUIRE(FILE="dotx_mincond.txt", EXIST=file_exists)
      !       IF(.NOT.file_exists) THEN
      !             open(unit=11,file="dotx_mincond.txt")
      !             close(11)
      !             write(12,*) CD
      !             write(13,*) (DOT_TMP+ACCERR)
      !             open(unit=14,file="dotx.txt",position="append")
      !             open(unit=15,file="doty.txt",position="append")
      !             DO I=1,NPOIN
      !                   write(14,*) X(I)
      !                   write(15,*) Y(I)
      !             ENDDO
      !             close(14)
      !             close(15)
      !       ENDIF
      ! ELSEIF (CD.GT.2.21342596283245) THEN
      !       INQUIRE(FILE="dotx_maxcond.txt", EXIST=file_exists)
      !       IF(.NOT.file_exists) THEN
      !             open(unit=11,file="dotx_maxcond.txt")
      !             close(11)
      !             write(12,*) CD
      !             write(13,*) (DOT_TMP+ACCERR)
      !             open(unit=14,file="dotx.txt",position="append")
      !             open(unit=15,file="doty.txt",position="append")
      !             DO I=1,NPOIN      
      !                   write(14,*) X(I)
      !                   write(15,*) Y(I)
      !             ENDDO
      !             close(14)
      !             close(15)
      !       ENDIF
      ! ENDIF

      
      ! close(12)
      ! close(13)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
