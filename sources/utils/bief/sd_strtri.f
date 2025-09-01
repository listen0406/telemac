!> @brief SORTS IN ASCENDING ORDER THE INTEGER ARRAY 'IS'.
!!        OUTPUT :  IS(IND(I+1) >= IS(IND(I).
!!
!! @note IMPORTANT: INSPIRED FROM N3S 3.3  22/04/92  B.THOMAS
!!
!! @param[in]     IS  INTEGER ARRAY TO SORT IN ASCENDING ORDER
!! @param[in]     N   LENGTH OF IS
!! @param[in,out] IND PERMUTATION ARRAY FOR ASCENDING ORDER IS
      SUBROUTINE SD_STRTRI
     &(IS,N,IND)
!
      USE BIEF, EX_SD_STRTRI => SD_STRTRI
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)    :: N
      INTEGER, INTENT(IN)    :: IS(N)
      INTEGER, INTENT(INOUT) :: IND(N)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,I1,K
!
!-----------------------------------------------------------------------
!
      IND(1) = 1
!
      DO I = 2 , N
!
!--->   IS(1:I-1) IS SORTED
!
        I1 = I-1
        DO K = I1 , 1 , -1
!
!--->     FOR L > K+1  IS(IND(L)) > IS(I)
!
          IF(IS(IND(K)).GT.IS(I)) THEN
            IND(K+1) = IND(K)
          ELSE
            EXIT
          ENDIF
!
        ENDDO ! K
!
!--->   ASSERTION : IS(IND(K))
!
        IND(K+1)=I
!
      ENDDO ! I
!
!-----------------------------------------------------------------------
!
      RETURN
      END
