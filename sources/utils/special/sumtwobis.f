!                   ******************
                    SUBROUTINE SUMTWOBIS
!                   ******************
!
     &(N,P,RES)
!
!***********************************************************************
! PARALLEL   V7P3                                  24/02/2016
!***********************************************************************
!
!brief    CALCULATE A COMPENSATED SUM OF A VECTOR FOR P_DSUMERRBIS.
!       
!      THE SIZE OF P IS N, WITH N=2*NB_V AND NB_V IS THE NUMBER OF
!      PARTS.
!      WE HAVE [VALUE_1,ERR_1,VALUE_2,ERR_2,...,VALUE_NB_V,ERR_NB_V]
!history  R.NHEILI (Univerte de Perpignan, DALI)
!+        24/02/2016
!+        V7P3
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| N            |-->| INTEGER VECTOR SIZE
!| P            |-->| DOUBLE PRECISION VECTOR
!| RES          |<--| DOUBLE PRECISION VECTOR RESULT
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
      USE LIBEFT
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER ,INTENT(IN) ::N
      DOUBLE PRECISION, INTENT(IN) :: P(N)
      DOUBLE PRECISION, INTENT(OUT) :: RES
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION ERR, ACCERR1, ACCERR2
      INTEGER I, NB_V
!
!-----------------------------------------------------------------------
!
      RES=0.D0
      ERR=0.D0
      ACCERR1=0.D0
      ACCERR2=0.D0
      NB_V=N/2

      DO I = 1 , NB_V
        CALL twoSum_d(RES,P(I*2-1),RES,ERR)
        ACCERR1 = ACCERR1 + ERR

        ACCERR2 = ACCERR2 + P(I*2)
      END DO
      ACCERR1 = ACCERR1 + ACCERR2
      RES= RES + ACCERR1
!
!
!-----------------------------------------------------------------------
!
      END
