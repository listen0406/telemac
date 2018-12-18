!                    *****************
                  SUBROUTINE ENR_ICE2D
!                    *****************
!
     &(KNP,UPX,UPY,UPX0,UPY0)

      IMPLICIT NONE
      INTEGER, INTENT(IN) :: KNP
      DOUBLE PRECISION, INTENT(IN) :: UPX(KNP),UPY(KNP)
      DOUBLE PRECISION, INTENT(INOUT) :: UPX0(KNP),UPY0(KNP)
      INTEGER K

      DO K = 1, KNP
       UPX0(K)=UPX(K)
       UPY0(K)=UPY(K)
      ENDDO

      RETURN
      END SUBROUTINE ENR_ICE2D