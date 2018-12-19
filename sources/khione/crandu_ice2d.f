!                    *****************
                  SUBROUTINE CRANDU_ICE2D
!                    *****************
!
     &(ISEED,YEL)

      IMPLICIT NONE
      INTEGER, INTENT(INOUT) :: ISEED
      DOUBLE PRECISION, INTENT(OUT) :: YEL
      INTEGER :: ISEED1

      ISEED1 = ISEED*65539
      IF(ISEED1) 5,6,6
    5   ISEED1 = ISEED1 + 2147483647+1
    6   YEL = ISEED1
      YEL = YEL*0.4656613E-9
      ISEED=ISEED1

      RETURN
      END SUBROUTINE CRANDU_ICE2D
