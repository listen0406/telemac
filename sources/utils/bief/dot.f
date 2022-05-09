!                   *****************************
                    DOUBLE PRECISION FUNCTION DOT
!                   *****************************
!
     &(NPOIN,X,Y)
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
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
      DOUBLE PRECISION             :: ERR,ACCERR1 !,ACCERR2
!
!-----------------------------------------------------------------------
!
      DOT = 0.D0
      ACCERR1 = 0.D0
			! ACCERR2 = 0.D0
!
      DO I = 1 , NPOIN
				!Calcul souhaité
        !DOT = DOT + X(I)*Y(I)

        !twoProdSum_d: Dans LIBEFT et effectue DOT=DOT+X(I)*Y(I)
				!et stocke aussi l'erreur d'arrondi dans ERR
        CALL twoProdSum_d (X(I), Y(I), DOT, DOT, ERR)

				!On somme les erreurs entre elles car elles sont souvent du
				!même ordre de grandeur et donc vont pouvoir faire grossir
				!ACCERR1 pour pouvoir le réinjecter à la fin
        ACCERR1 = ACCERR1 + ERR
				
				! Double compensation
				! CALL twoSum_d(ACCERR1,ERR,ACCERR1,ERR)
				! ACCERR2 = ACCERR2 + ERR
      ENDDO
			! Double compensation
			! ACCERR1 = ACCERR1 + ACCERR2
			!On réinjecte l'erreur totale dans le résultat
      DOT = DOT + ACCERR1
!
!-----------------------------------------------------------------------
!
      RETURN
      END
