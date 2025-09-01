!> @brief CHECKS IF A CHARACTER STRING IS COMPRISED IN ANOTHER.
!!        INCLUS=.TRUE. MEANS 'C2 IS COMPRISED IN C1'.
!!
!! @param[in]     C1 CHARACTER STRING WHERE C2 IS LOOKED FOR
!! @param[in]     C2 CHARACTER STRING LOOKED FOR INTO C1
      LOGICAL FUNCTION INCLUS
     &( C1 , C2 )
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
      CHARACTER(LEN=*) C1 , C2
!
      INTEGER I,LC1,LC2
!
      INTRINSIC LEN
!
!-----------------------------------------------------------------------
!
      INCLUS = .FALSE.
!
      LC1 = LEN(C1)
      LC2 = LEN(C2)
      IF(LC2.GT.LC1) GO TO 1000
!
      I = 0
10    I = I + 1
      IF(I.GT.LC1-LC2+1) GO TO 1000
!
      IF(C1(I:I+LC2-1).NE.C2(1:LC2)) GO TO 10
!
      INCLUS = .TRUE.
!
1000  CONTINUE
!
!-----------------------------------------------------------------------
!
      RETURN
      END
