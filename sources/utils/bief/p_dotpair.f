!                   *********************
                    SUBROUTINE P_DOTPAIR
!                   *********************
!
     &(NPOIN,X,Y,IFAC,PAIR)
!
!***********************************************************************
! BIEF   V7                                  24/02/2016
!***********************************************************************
!
!brief     SCALAR PRODUCT OF VECTORS X AND Y (SIZE NPOIN)
!+                TAKING PARALLELISM INTO ACCOUNT
!+                RETURN THE PAIR RESULT AND ERROR
!
!history  R.NHEILI (Univerte de Perpignan, DALI)
!+        24/02/2016
!+        V7P3
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| FAC            |-->| FAC=1/(NUMBER OF NEIGHBOURING SUB-DOMAINS)
!| NPOIN          |-->| SIZE OF X AND Y
!| X              |-->| VECTOR
!| Y              |-->| VECTOR
!| PAIR           |-->| DOT RESULT AND DOT ERROR
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF, EX_P_DOTPAIR => P_DOTPAIR
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
!
      INTEGER, INTENT(IN) :: NPOIN
      DOUBLE PRECISION, INTENT(IN) :: X(NPOIN),Y(NPOIN)
      INTEGER, INTENT(IN)          :: IFAC(NPOIN)
      DOUBLE PRECISION, INTENT(OUT) ::PAIR(2)

!+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
!
      DOUBLE PRECISION :: ACCERR,PROD,ERR1,ERR2
      DOUBLE PRECISION :: TMP_DOT
      INTEGER I
!
!-----------------------------------------------------------------------
!
      TMP_DOT=0.D0
      ACCERR=0.D0
      PROD=0.D0
      ERR1=0.D0
      ERR2=0.D0
      PAIR=0.D0
      IF  (NPOIN .EQ. 0) THEN
        PAIR=0.D0
        RETURN
      END IF
!
      DO I = 1 , NPOIN
        CALL TWOPROD(X(I),Y(I)*IFAC(I),PROD,ERR1)
        CALL TWOSUM(TMP_DOT,PROD,TMP_DOT,ERR2)
        ACCERR=ACCERR+(ERR2+ERR1)
      END DO
      CALL TWOSUM(TMP_DOT,ACCERR,PAIR(1),PAIR(2))
!-----------------------------------------------------------------------
!
      RETURN
      END
