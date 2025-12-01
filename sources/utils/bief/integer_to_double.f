!> @brief Retrieving a double precision array from an I8 integer.
!!
!! @warning See also double_to_integer.
!!
!! @param[in]     OP IF '=', X REINITIALISED, IF '+' ADDITION TO X
!! @param[in]     IX INTEGER ARRAY CODING THE REAL ARRAY
!! @param[in,out] X  DOUBLE PRECISION ARRAY TO BE CODED
!! @param[in]     N  NUMBER OF POINTS IN THE ARRAYS X AND IX
!! @param[in]     QT THE QUANTUM USED FOR CODING
      SUBROUTINE INTEGER_TO_DOUBLE
     &(OP,IX,X,N,QT)
!
      USE BIEF, EX_INTEGER_TO_DOUBLE => INTEGER_TO_DOUBLE
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER         , INTENT(IN)    :: N
      INTEGER(KIND=K8), INTENT(IN)    :: IX(N)
      DOUBLE PRECISION, INTENT(IN)    :: QT
      DOUBLE PRECISION, INTENT(INOUT) :: X(N)
      CHARACTER(LEN=1), INTENT(IN)    :: OP
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
!
!-----------------------------------------------------------------------
!     RETRIEVING THE DOUBLE PRECISION VALUE
!-----------------------------------------------------------------------
!
      IF(OP.EQ.'=') THEN
        DO I=1,N
          X(I)=DBLE(IX(I))*QT
        ENDDO
      ELSEIF(OP.EQ.'+') THEN
        DO I=1,N
          X(I)=X(I)+DBLE(IX(I))*QT
        ENDDO
      ELSE
        WRITE(LU,*) 'INTEGER_TO_DOUBLE: OPERATION ',OP,' UNKNOWN'
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
