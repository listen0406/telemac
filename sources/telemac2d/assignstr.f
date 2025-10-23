!> @brief ASSIGNS STRICKLER VALUES.
!!
!! @param[in,out] CHESTR FRICTION COEFFICIENT
!! @param[in]     SETSTR SET OF STRICKLERS' (ZONES)
!! @param[in]     PZONE  TABLE OF ZONES
!! @param[in]     NZONE  NUMBER OF ZONES
!! @param[in]     NPOIN  NUMBER OF POINTS
      SUBROUTINE ASSIGNSTR
     &(CHESTR,SETSTR,PZONE,NZONE,NPOIN)
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ), INTENT(INOUT)   :: CHESTR
      TYPE(BIEF_OBJ), INTENT(IN)      :: SETSTR
      INTEGER, INTENT(IN)             :: PZONE(*)
      INTEGER, INTENT(IN)             :: NZONE
      INTEGER, INTENT(IN)             :: NPOIN
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,J
!
!---------------------------------------------------------------------
!
      IF(NZONE.GT.0) THEN
        DO J=1,NZONE
          DO I=1,NPOIN
            IF (PZONE(I).EQ.J) CHESTR%R(I)=SETSTR%R(J)
          ENDDO
        ENDDO
      ELSE
        CALL OS('X=Y     ',X=CHESTR,Y=SETSTR)
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
