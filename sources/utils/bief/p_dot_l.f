!                   *******************************
                        SUBROUTINE P_DOT_L
!                   *******************************
!
     &(NPOIN,X,Y,IFAC,PAIRBIS)
!
!***********************************************************************
! BIEF   V7P1
!***********************************************************************
!
!brief    SCALAR PRODUCT OF VECTORS X AND Y (SIZE NPOIN)
!+                TAKING PARALLELISM INTO ACCOUNT.
!
!history  REINHARD HINKELMANN (HANNOVER UNI.)
!+
!+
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
!history  J-M HERVOUET (EDF LAB, LNHE)
!+        10/06/2015
!+        V7P1
!+   Moving from double precision FAC to integer IFAC.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| FAC            |-->| FAC=1/(NUMBER OF NEIGHBOURING SUB-DOMAINS)
!| NPOIN          |-->| SIZE OF X AND Y
!| X              |-->| VECTOR
!| Y              |-->| VECTOR
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF, EX_P_DOT => P_DOT, EX_P_DOT_L => P_DOT_L
!
      USE DECLARATIONS_SPECIAL
      USE LIBEFT
      IMPLICIT NONE
!
!+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
!
      INTEGER, INTENT(IN) :: NPOIN
!
      DOUBLE PRECISION, INTENT(IN) :: X(NPOIN),Y(NPOIN)
      INTEGER, INTENT(IN)          :: IFAC(NPOIN)
      DOUBLE PRECISION, INTENT(OUT) :: PAIRBIS(2)
!
!+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
!
      INTEGER I
      DOUBLE PRECISION        :: ACCERR,ERR1,ERR2,ERR3,P_DOT_TMP,TMP
!
!-----------------------------------------------------------------------
!
      P_DOT_TMP = 0.D0
      ACCERR = 0.D0
!
      DO I = 1 , NPOIN
      !   P_DOT = P_DOT + X(I)*Y(I)*IFAC(I)
      ! On ne compense pas cette opération parce que IFAC(I)= 0 ou 1
        TMP = Y(I)*IFAC(I)
        CALL twoProdSum_d (X(I), TMP, P_DOT_TMP, P_DOT_TMP, ERR1)
        ACCERR = ACCERR + ERR1
        
        ! CALL twoProd_d(X(I),Y(I),TMP,ERR1)
        ! CALL twoProd_d(TMP,IFAC(I),TMP,ERR2)
        ! CALL twoSum_d(P_DOT_TMP,TMP,P_DOT_TMP,ERR3)
        ! ACCERR = ACCERR + (ERR1*IFAC(I) + ERR2)+ ERR3

      ENDDO
      ! P_DOT = P_DOT + ACCERR
      PAIRBIS(1) = P_DOT_TMP
      PAIRBIS(2) = ACCERR
!
!-----------------------------------------------------------------------
!
      RETURN
      END

